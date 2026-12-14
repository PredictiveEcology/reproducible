## A download killed outright (SIGKILL) never runs its on.exit(), so its staging folder and
## `.part` file stayed in the download folder for good.

plantLeftovers <- function(dir, ageDays = 2) {
  old <- Sys.time() - ageDays * 86400
  stage <- file.path(dir, ".reproducibleDownload_abcd1234")
  dir.create(stage, recursive = TRUE)
  emptyStage <- file.path(dir, ".reproducibleDownload_empty001")
  dir.create(emptyStage)
  freshStage <- file.path(dir, ".reproducibleDownload_fresh001")
  dir.create(freshStage)
  oldPart <- file.path(stage, ".file.bin.1a2b3c.part")
  freshPart <- file.path(freshStage, ".file.bin.7a8b9c.part")
  unrelated <- file.path(dir, "unrelated_old_file.txt")
  userPart <- file.path(dir, ".mydata.part") # a user's file; reproducible never makes one here
  userPartDir <- file.path(dir, ".foo.part")
  dir.create(userPartDir)
  for (f in c(oldPart, freshPart, unrelated, userPart, file.path(userPartDir, "a.txt")))
    writeLines("x", f)
  Sys.setFileTime(c(oldPart, file.path(userPartDir, "a.txt"), unrelated, userPart), old)
  Sys.setFileTime(c(stage, emptyStage, userPartDir), old)
  list(stage = stage, emptyStage = emptyStage, oldPart = oldPart, freshPart = freshPart,
       freshStage = freshStage, unrelated = unrelated, userPart = userPart,
       userPartDir = userPartDir)
}

expectSwept <- function(p) {
  expect_false(file.exists(p$stage))
  expect_false(file.exists(p$emptyStage))
  expect_false(file.exists(p$oldPart))
  expect_true(file.exists(p$freshPart))
  expect_true(file.exists(p$freshStage))
  expect_true(file.exists(p$unrelated))
  expect_true(file.exists(p$userPart))
  expect_true(dir.exists(p$userPartDir))
}

downloadInto <- function(dest, srv) {
  suppressMessages(prepInputs(url = srv$url, destinationPath = dest, fun = NA, useCache = FALSE))
}

test_that("a download removes the stale leftovers of killed downloads in its folder", {
  skip_on_cran()
  testInit()
  srv <- startTestHttpServer(as.raw(sample(0:255, 1e4, TRUE)))
  on.exit(srv$stop(), add = TRUE)
  dest <- checkPath(file.path(tmpdir, "dest"), create = TRUE)
  p <- plantLeftovers(dest)

  downloadInto(dest, srv)

  expect_true(file.exists(file.path(dest, "file.bin")))
  expectSwept(p)
})

test_that("the sweep also runs in the shared stash", {
  skip_on_cran()
  testInit()
  srv <- startTestHttpServer(as.raw(sample(0:255, 1e4, TRUE)))
  on.exit(srv$stop(), add = TRUE)
  shared <- checkPath(file.path(tmpdir, "shared"), create = TRUE)
  dest <- checkPath(file.path(tmpdir, "dest"), create = TRUE)
  p <- plantLeftovers(shared)
  withr::local_options(reproducible.destinationPathShared = shared)

  downloadInto(dest, srv)

  expectSwept(p)
})

test_that("reproducible.stalePartHours decides what is stale", {
  skip_on_cran()
  testInit()
  dest <- checkPath(file.path(tmpdir, "dest"), create = TRUE)
  stage <- file.path(dest, ".reproducibleDownload_abcd1234")
  dir.create(stage)
  writeLines("x", file.path(stage, ".f.1a2b3c.part"))
  Sys.setFileTime(c(stage, file.path(stage, ".f.1a2b3c.part")), Sys.time() - 2 * 3600)

  reproducible:::.sweepStaleDownloadParts(dest) # default 24 h
  expect_true(dir.exists(stage))
  for (h in list(NA, "NA", -1)) {
    withr::local_options(reproducible.stalePartHours = h)
    reproducible:::.sweepStaleDownloadParts(dest)
    expect_true(dir.exists(stage))
  }
  withr::local_options(reproducible.stalePartHours = "1") # a character still works
  reproducible:::.sweepStaleDownloadParts(dest)
  expect_false(dir.exists(stage))
})

test_that("a recently written file keeps its staging folder; a symlink is not followed", {
  skip_on_cran()
  skip_on_os("windows")
  testInit()
  dest <- checkPath(file.path(tmpdir, "dest"), create = TRUE)
  p <- plantLeftovers(dest)
  Sys.setFileTime(p$stage, Sys.time() - 2 * 86400)
  Sys.setFileTime(p$oldPart, Sys.time()) # still being written
  file.symlink("..", file.path(p$emptyStage, "up")) # would lead to all of dest
  Sys.setFileTime(p$emptyStage, Sys.time() - 2 * 86400)
  elsewhere <- checkPath(file.path(tmpdir, "elsewhere"), create = TRUE)
  file.symlink(elsewhere, file.path(dest, ".reproducibleDownload_link00001"))

  expect_no_warning(reproducible:::.sweepStaleDownloadParts(dest))
  expect_true(dir.exists(p$stage))
  expect_true(dir.exists(elsewhere))
  expect_true(file.exists(file.path(dest, ".reproducibleDownload_link00001")))
  expect_false(dir.exists(p$emptyStage)) # the link in it did not keep it alive
})

test_that("0 hours is taken as 1, and an option that is not a number does not stop a download", {
  skip_on_cran()
  testInit()
  dest <- checkPath(file.path(tmpdir, "dest"), create = TRUE)
  stage <- file.path(dest, ".reproducibleDownload_abcd1234")
  dir.create(stage)
  Sys.setFileTime(stage, Sys.time() - 600) # 10 minutes: maybe a slow download still running
  withr::local_options(reproducible.stalePartHours = 0)
  reproducible:::.sweepStaleDownloadParts(dest)
  expect_true(dir.exists(stage))
  withr::local_options(reproducible.stalePartHours = function() 1)
  expect_no_error(reproducible:::.sweepStaleDownloadParts(dest))
  expect_true(dir.exists(stage))
})
