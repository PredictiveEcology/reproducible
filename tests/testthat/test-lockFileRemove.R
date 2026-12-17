## Lock files are deleted when their lock is released (reproducible.lockFileRemove), so a cache does not
## keep one empty <cacheId>.lock and <cacheId>.tags.lock per entry for ever.

test_that("Cache() leaves no lock files behind", {
  skip_on_os("windows") # the file is kept there
  testInit(opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = FALSE))
  a <- Cache(rnorm, 3, cachePath = tmpCache)
  a <- Cache(rnorm, 3, cachePath = tmpCache) # a hit, which rewrites the tags
  expect_length(dir(CacheStorageDir(tmpCache), pattern = "\\.lock$"), 0L)
})

## A hit held the entry's lock until Cache() returned, so the tag rewrites that follow the load
## (accessed time, url records) kept every other reader of the entry waiting.
test_that("a Cache() hit frees the entry's lock before it records urls", {
  skip_on_os("windows") # the file is kept there
  testInit(opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = FALSE))
  lockHeld <- NULL
  record <- .maybeRecordUrlForCache
  testthat::local_mocked_bindings(.maybeRecordUrlForCache = function(callList, keyFull, cachePaths, ..., isHit) {
    lockHeld <<- c(lockHeld, setNames(file.exists(file.path(
      CacheStorageDir(cachePaths[[1]]), paste0(keyFull$key, suffixLockFile()))), isHit))
    record(callList, keyFull, cachePaths, ..., isHit = isHit)
  })
  a <- Cache(rnorm, 3, cachePath = tmpCache)
  b <- Cache(rnorm, 3, cachePath = tmpCache)
  expect_identical(c(a), c(b))
  expect_identical(lockHeld, c("FALSE" = TRUE, "TRUE" = FALSE)) # held while computing; free after a hit's load
})

test_that("reproducible.lockFileRemove = FALSE keeps the lock files", {
  testInit(opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = FALSE,
                       reproducible.lockFileRemove = FALSE))
  a <- Cache(rnorm, 3, cachePath = tmpCache)
  expect_true(length(dir(CacheStorageDir(tmpCache), pattern = "\\.lock$")) > 0L)
})

test_that("checkSameCacheId() finds an entry's files by name", {
  d <- withr::local_tempdir()
  withr::local_options(reproducible.useDBI = FALSE)
  file.create(file.path(d, c("abc.qs2", "abc.dbFile.qs2", "abc.lock", "abc.tags.lock",
                             "abcd.rds", "xabc.qs2", "abc_r_1.tif")))
  ## the storage file only: tag files, locks, rasters and other entries are not it
  expect_identical(checkSameCacheId(file.path(d, "abc.rds")), "abc.qs2")
  file.create(file.path(d, "abc.rds"))
  expect_identical(checkSameCacheId(file.path(d, "abc.rds")), c("abc.qs2", "abc.rds"))
  expect_identical(checkSameCacheId(file.path(d, "zzz.qs2")), character(0))
})

## Readers share an entry's lock, so its file can only go when the last of them lets go: removing it
## under another reader would let a writer lock a new file while that reader still reads.
test_that("a shared lock file stays while another process reads, and the last reader removes it", {
  skip_on_cran()
  skip_on_os("windows") # the file is kept there
  withr::local_options(reproducible.lockFileRemove = TRUE)
  tmpdir <- withr::local_tempdir()
  lf <- file.path(tmpdir, "entry.lock")
  held <- paste0(lf, ".held")
  release <- paste0(lf, ".release")
  done <- paste0(lf, ".done")
  script <- file.path(tmpdir, "reader.R")
  writeLines(c(
    childProcessPreamble(),
    sprintf('l <- reproducible:::acquireLockFile("%s", exclusive = FALSE, verbose = -1)', lf),
    sprintf('file.create("%s")', held),
    sprintf('for (i in 1:1200) if (file.exists("%s")) break else Sys.sleep(0.1)', release),
    'reproducible:::releaseLockFile(l)',
    sprintf('file.create("%s")', done)
  ), script)
  system2(file.path(R.home("bin"), "Rscript"), shQuote(script), stdout = FALSE, stderr = FALSE, wait = FALSE)
  withr::defer(file.create(release)) # lets the reader end, also if the test fails
  for (i in 1:600) if (file.exists(held)) break else Sys.sleep(0.1)
  skip_if_not(file.exists(held), "the background process did not get the lock")

  l <- acquireLockFile(lf, exclusive = FALSE, verbose = -1)
  expect_true(isTRUE(attr(l, "shared")))
  releaseLockFile(l)
  expect_true(file.exists(lf)) # the other reader still holds it

  file.create(release)
  for (i in 1:600) if (file.exists(done)) break else Sys.sleep(0.1)
  expect_true(file.exists(done))
  expect_false(file.exists(lf)) # the last reader removed it
})
