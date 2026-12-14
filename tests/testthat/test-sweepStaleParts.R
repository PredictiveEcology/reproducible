## A download killed outright (SIGKILL) never runs its on.exit(), so its staging folder and
## `.part` file stayed in the download folder for good.

plantLeftovers <- function(dir, ageDays = 2) {
  old <- Sys.time() - ageDays * 86400
  stage <- file.path(dir, ".reproducibleDownload_abcd1234")
  dir.create(stage, recursive = TRUE)
  emptyStage <- file.path(dir, ".reproducibleDownload_empty001")
  dir.create(emptyStage)
  partInStage <- file.path(stage, ".file.bin.1a2b3c.part")
  oldPart <- file.path(dir, ".file.bin.4d5e6f.part")
  freshPart <- file.path(dir, ".file.bin.7a8b9c.part")
  unrelated <- file.path(dir, "unrelated_old_file.txt")
  for (f in c(partInStage, oldPart, freshPart, unrelated)) writeLines("x", f)
  Sys.setFileTime(c(partInStage, oldPart, unrelated), old)
  Sys.setFileTime(c(stage, emptyStage), old)
  list(stage = stage, emptyStage = emptyStage, oldPart = oldPart, freshPart = freshPart,
       unrelated = unrelated)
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
  expect_false(file.exists(p$stage))
  expect_false(file.exists(p$emptyStage))
  expect_false(file.exists(p$oldPart))
  expect_true(file.exists(p$freshPart))
  expect_true(file.exists(p$unrelated))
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

  expect_false(file.exists(p$stage))
  expect_false(file.exists(p$emptyStage))
  expect_false(file.exists(p$oldPart))
  expect_true(file.exists(p$freshPart))
  expect_true(file.exists(p$unrelated))
})

test_that("a staging folder with a recently written file is kept; the threshold is an option", {
  skip_on_cran()
  testInit()
  dest <- checkPath(file.path(tmpdir, "dest"), create = TRUE)
  p <- plantLeftovers(dest)
  Sys.setFileTime(p$stage, Sys.time() - 2 * 86400)
  Sys.setFileTime(file.path(p$stage, ".file.bin.1a2b3c.part"), Sys.time()) # still being written

  reproducible:::.sweepStaleDownloadParts(dest)
  expect_true(file.exists(p$stage))
  expect_false(file.exists(p$emptyStage))

  withr::local_options(reproducible.stalePartHours = 1)
  reproducible:::.sweepStaleDownloadParts(dest)
  expect_true(file.exists(p$stage)) # the part was written just now
  withr::local_options(reproducible.stalePartHours = NA)
  expect_true(file.exists(p$unrelated))
})
