## Coverage for .guessFileExtension() (R/preProcess.R) and lockFile() (R/GPT2.R).
##
## .guessFileExtension identifies a downloaded file by magic number when the URL
## gave no usable extension -- that is how prepInputs decides whether something
## is an archive at all. lockFile serialises concurrent writers of the same
## cacheId on the file-backed backend.
##
## No network, no Drive.

test_that(".guessFileExtension identifies archives by magic number", {
  skip_on_os("windows")
  skip_if_not(nzchar(Sys.which("file")), "`file` binary not available")
  testInit()

  ## Built with absolute paths -- no setwd(), whose restore races testInit()'s
  ## tempdir cleanup. Only the magic number matters here, not the archive's
  ## internal paths.
  plain <- file.path(tmpdir, "plain.txt")
  writeLines("hello", plain)
  suppressWarnings(utils::zip(file.path(tmpdir, "z.zip"), plain, flags = "-q"))
  utils::tar(file.path(tmpdir, "t.tar"), plain)

  ## Recognised container formats come back with a leading dot, ready to paste
  ## onto a filename.
  expect_identical(.guessFileExtension(file.path(tmpdir, "z.zip")), ".zip")
  expect_identical(.guessFileExtension(file.path(tmpdir, "t.tar")), ".tar")

  ## Anything it cannot identify as an archive is NULL, not a guess -- prepInputs
  ## treats NULL as "not an archive" and uses the file as-is.
  expect_null(.guessFileExtension(file.path(tmpdir, "plain.txt")))
})

test_that(".guessFileExtension returns NULL rather than erroring on the Windows path", {
  testInit()

  writeLines("hello", file.path(tmpdir, "plain.txt"))

  ## The Windows branch shells out to a cygwin `file.exe` that will not exist
  ## here. It is wrapped in tryCatch precisely so a missing tool yields NULL
  ## instead of failing the download. Reachable only because the branch tests
  ## isWindows() rather than .Platform directly.
  local_mocked_bindings(isWindows = function() TRUE)
  expect_null(.guessFileExtension(file.path(tmpdir, "plain.txt")))
})

test_that("lockFile takes a lock on the file-backed backend", {
  skip_if_not_installed("filelock")
  testInit()

  withr::local_options(reproducible.useDBI = FALSE)
  cp <- checkPath(file.path(tmpdir, "cache"), create = TRUE)

  lock <- lockFile(cp, "abc123")

  ## A real lock object comes back, and the lock file is named for the cacheId,
  ## so two processes computing DIFFERENT cacheIds never block each other.
  expect_s3_class(lock, "filelock_lock")
  expect_true(any(grepl("abc123", dir(CacheStorageDir(cp)))))

  ## The storage dir is created if absent -- lockFile is called before anything
  ## else has necessarily written there.
  expect_true(dir.exists(CacheStorageDir(cp)))

  filelock::unlock(lock)
})

test_that("lockFile takes a real lock under the DBI backend too", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("filelock")
  testInit()

  withr::local_options(reproducible.useDBI = TRUE)
  skip_if_not(useDBI())
  cp <- checkPath(file.path(tmpdir, "cacheDBI"), create = TRUE)

  ## This used to expect NULL, on the reasoning that "SQLite does its own locking".
  ## SQLite's locking -- WAL plus busy_timeout -- serialises writes to the database
  ## file. It says nothing about the user's function: two processes with a cold key
  ## both miss, both compute, and both then write their result. Deduplicating the
  ## COMPUTE is what this per-key lock is for, so it is needed under both backends.
  lock <- lockFile(cp, "abc123")
  expect_s3_class(lock, "filelock_lock")
  expect_true(any(grepl("abc123", dir(CacheStorageDir(cp)))))
  filelock::unlock(lock)
})

test_that("concurrent tag writes to one entry lose none of them", {
  skip_on_os("windows")
  skip_on_cran()
  skip_if_not_installed("filelock")
  withr::local_options(reproducible.useDBI = FALSE)
  cp <- withr::local_tempdir()
  id <- "concurrent1"
  checkPath(CacheStorageDir(cp), create = TRUE)
  saveDBFileSingle(data.table::data.table(cacheId = id, tagKey = "seed", tagValue = "0",
                                          createdDate = as.character(Sys.time())), cp, id)
  nProc <- 4L
  nEach <- 100L
  script <- file.path(cp, "writer.R")
  go <- file.path(cp, "go")
  ## Each writer waits for `go`, created once all are loaded, so their writes overlap.
  writeLines(c(
    childProcessPreamble(),
    'p <- commandArgs(trailingOnly = TRUE)[1]',
    'options(reproducible.useDBI = FALSE)',
    sprintf('file.create(paste0("%s", p))', file.path(cp, "ready")),
    sprintf('while (!file.exists("%s")) Sys.sleep(0.05)', go),
    sprintf('for (i in seq_len(%d)) reproducible::.addTagsRepo(cacheId = "%s", cachePath = "%s", tagKey = paste0("writer", p), tagValue = as.character(i))',
            nEach, id, cp),
    'cat("WRITER DONE\\n")'
  ), script)
  logs <- file.path(cp, paste0("writer", seq_len(nProc), ".log"))
  Rscript <- file.path(R.home("bin"), "Rscript")
  Map(function(p, lg) system2(Rscript, c(shQuote(script), p), stdout = lg, stderr = lg, wait = FALSE),
      seq_len(nProc), logs)
  finished <- function() vapply(logs, function(lg) file.exists(lg) &&
                                  any(grepl("^WRITER DONE|^Error", readLines(lg, warn = FALSE))), logical(1))
  deadline <- Sys.time() + 300
  while (sum(file.exists(paste0(file.path(cp, "ready"), seq_len(nProc)))) < nProc &&
         !all(finished()) && Sys.time() < deadline) Sys.sleep(0.1)
  file.create(go)
  deadline <- Sys.time() + 300
  while (!all(finished()) && Sys.time() < deadline) Sys.sleep(0.5)
  expect_true(all(vapply(logs, function(lg) "WRITER DONE" %in% readLines(lg, warn = FALSE), logical(1))))
  tags <- loadFile(CacheDBFileSingle(cachePath = cp, cacheId = id), cacheId = id, cachePath = cp,
                   drv = NULL, conn = NULL)
  expect_equal(sum(startsWith(tags$tagKey, "writer")), nProc * nEach)
})

## filelock's main branch (and the PredictiveEcology fork) says "Can't open lock file", 1.0.3 says
## "Cannot open lock file"; acquireLockFile() matched only the second, so with the first an
## inaccessible or fd-starved lock file stopped the job instead of being retried.
test_that("acquireLockFile() retries an unopenable lock file under either filelock wording", {
  skip_if_not_installed("filelock")
  testInit()
  lockFn <- filelock::lock
  for (wording in c("Can't open lock file `%s`: Too many open files.",
                    "Cannot open lock file: Too many open files")) {
    lp <- file.path(tmpdir, paste0(basename(tempfile()), ".lock"))
    tries <- 0L
    testthat::local_mocked_bindings(lock = function(path, ...) {
      tries <<- tries + 1L
      if (tries == 1L) stop(sprintf(wording, path)) else lockFn(path, ...)
    }, .package = "filelock")
    lck <- acquireLockFile(lp, verbose = -1)
    expect_s3_class(lck, "filelock_lock")
    expect_identical(tries, 2L)
    filelock::unlock(lck)
  }
})
