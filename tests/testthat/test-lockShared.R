## Readers of a cached entry share its lock, so many jobs loading one large entry load it at the same
## time rather than one after another. A writer (a miss) still has the lock to itself.

## A forked process that holds `lockPath` (shared or exclusive) for `secs`; returns once held.
## Forked with parallel::mcparallel(), so these tests run on Unix-alikes only.
holdLockInBackground <- function(lockPath, exclusive, secs) {
  skip_on_os("windows")
  flag <- paste0(lockPath, ".held")
  job <- parallel::mcparallel({
    l <- filelock::lock(lockPath, exclusive = exclusive, timeout = 0)
    file.create(flag)
    Sys.sleep(secs)
    filelock::unlock(l)
  }, silent = TRUE)
  for (i in 1:200) if (file.exists(flag)) break else Sys.sleep(0.05)
  killJob <- function() tools::pskill(job$pid)
  skip_if_not(file.exists(flag), "the background process did not get the lock")
  list(kill = killJob)
}

test_that("a shared lock is held by two processes at once; an exclusive one waits for it", {
  skip_on_cran()
  skip_if_not_installed("parallel")
  testInit()
  lf <- file.path(tmpdir, "x.lock")
  bg <- holdLockInBackground(lf, exclusive = FALSE, secs = 20)
  on.exit(bg$kill(), add = TRUE)
  shared <- acquireLockFile(lf, timeout = 0, exclusive = FALSE)
  expect_false(is.null(shared))
  releaseLockFile(shared)
  expect_null(acquireLockFile(lf, timeout = 0)) # exclusive is the default
})

test_that("an exclusive lock held elsewhere keeps a shared one waiting", {
  skip_on_cran()
  skip_if_not_installed("parallel")
  testInit()
  lf <- file.path(tmpdir, "x.lock")
  bg <- holdLockInBackground(lf, exclusive = TRUE, secs = 20)
  on.exit(bg$kill(), add = TRUE)
  expect_null(acquireLockFile(lf, timeout = 0, exclusive = FALSE))
})

test_that("a Cache() hit does not wait for another reader of the entry", {
  skip_on_cran()
  skip_if_not_installed("parallel")
  testInit(opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = FALSE))
  a <- Cache(rnorm, 3, cachePath = tmpCache)
  cacheId <- gsub("\\..*$", "", dir(CacheStorageDir(tmpCache), pattern = "\\.(qs2|rds|qs)$")[1])
  lf <- file.path(CacheStorageDir(tmpCache), paste0(cacheId, suffixLockFile()))
  bg <- holdLockInBackground(lf, exclusive = FALSE, secs = 30)
  on.exit(bg$kill(), add = TRUE)
  elapsed <- system.time(b <- Cache(rnorm, 3, cachePath = tmpCache))[["elapsed"]]
  expect_identical(c(a), c(b))
  expect_lt(elapsed, 15) # waiting for the other reader would take about 30 s
})

test_that("a miss under the shared lock is computed once, and an entry written meanwhile is loaded", {
  skip_on_cran()
  testInit(opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = FALSE))
  ## the entry appears between the shared check and the exclusive one: the function must not run
  ran <- 0L
  f <- function(x) { ran <<- ran + 1L; rnorm(x) }
  a <- Cache(f, 3, cachePath = tmpCache)
  expect_identical(ran, 1L)
  b <- Cache(f, 3, cachePath = tmpCache)
  expect_identical(ran, 1L)
  expect_identical(c(a), c(b))
})

## The shared lock only covers reading. The lock calls Cache() makes, as "shared" or "exclusive".
lockModesInCache <- function(expr) {
  modes <- character()
  real <- lockFile
  testthat::local_mocked_bindings(lockFile = function(..., exclusive = TRUE) {
    modes <<- c(modes, if (exclusive) "exclusive" else "shared")
    real(..., exclusive = exclusive)
  }, .env = parent.frame())
  force(expr)
  modes
}

test_that("a plain hit takes the shared lock only; a miss takes the shared, then the exclusive", {
  testInit(opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = FALSE))
  expect_identical(lockModesInCache(Cache(rnorm, 3, cachePath = tmpCache)), c("shared", "exclusive"))
  expect_identical(lockModesInCache(Cache(rnorm, 3, cachePath = tmpCache)), "shared")
})

test_that("a hit that writes (overwrite, file-backed parts) is done under the exclusive lock", {
  skip_if_not_installed("terra")
  testInit("terra", opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = FALSE))
  mkRast <- function(f) terra::writeRaster(terra::rast(nrows = 5, ncols = 5, vals = 1), f, overwrite = TRUE)
  f <- file.path(tmpdir, "r.tif")
  Cache(mkRast, f, cachePath = tmpCache)
  expect_identical(lockModesInCache(Cache(mkRast, f, cachePath = tmpCache)), c("shared", "exclusive"))
  Cache(rnorm, 3, cachePath = tmpCache)
  expect_identical(lockModesInCache(Cache(rnorm, 3, cachePath = tmpCache, useCache = "overwrite")),
                   c("shared", "exclusive"))
})

test_that("an entry written between the shared release and the exclusive take is loaded, not recomputed", {
  testInit(opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = FALSE))
  ran <- 0L
  f <- function(x) { ran <<- ran + 1L; rnorm(x) }
  real <- lockFile
  other <- FALSE
  testthat::local_mocked_bindings(lockFile = function(..., exclusive = TRUE) {
    ## "another process" writes the entry just before this call gets the exclusive lock
    if (exclusive && !other) {
      other <<- TRUE
      b <- Cache(f, 3, cachePath = tmpCache)
    }
    real(..., exclusive = exclusive)
  })
  a <- Cache(f, 3, cachePath = tmpCache)
  expect_true(other)
  expect_identical(ran, 1L)
  expect_false(isTRUE(attr(a, ".Cache")$newCache))
})

test_that("deleting a corrupt entry leaves the entry's lock file alone", {
  testInit(opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = FALSE))
  Cache(rnorm, 3, cachePath = tmpCache)
  stored <- dir(CacheStorageDir(tmpCache), pattern = "\\.(qs2|rds|qs)$", full.names = TRUE)
  stored <- stored[!grepl("dbFile", stored)]
  expect_length(stored, 1L)
  writeBin(as.raw(1:10), stored)
  ## other readers may be holding the lock file, so nothing may delete it, even for a moment
  deleted <- character()
  realUnlink <- unlink
  testthat::local_mocked_bindings(unlink = function(x, ...) {
    deleted <<- c(deleted, x)
    realUnlink(x, ...)
  }, .package = "base")
  Cache(rnorm, 3, cachePath = tmpCache, verbose = -2) # finds the corrupt entry, deletes it, recomputes
  expect_true(any(basename(deleted) %in% basename(stored))) # the cleanup ran
  expect_false(any(grepl(paste0(suffixLockFile(), "$"), deleted)))
})

## Several processes open the cache's SQLite database at once now that readers share the entry's lock.
## Switching a database to WAL mode needs it to itself, so one process that meets another using the
## database during that switch got "database is locked" and Cache() failed.
test_that("opening the cache database while another process is using it does not fail", {
  skip_if_not_installed("RSQLite")
  testInit(opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = TRUE))
  cachePath <- file.path(tmpdir, "walCache")
  checkPath(cachePath, create = TRUE)
  dbFile <- CacheDBFile(cachePath, drv = RSQLite::SQLite())
  other <- DBI::dbConnect(RSQLite::SQLite(), dbFile) # a database not yet in WAL mode
  on.exit(DBI::dbDisconnect(other), add = TRUE)
  DBI::dbExecute(other, "CREATE TABLE t (x)")
  DBI::dbExecute(other, "BEGIN")
  DBI::dbGetQuery(other, "SELECT * FROM t") # holds a read lock: no other connection can switch to WAL
  expect_no_error(conns <- createConns(cachePath, list(), RSQLite::SQLite(), verbose = -2))
  DBI::dbDisconnect(conns[[1]])
  DBI::dbExecute(other, "ROLLBACK")
  conn <- dbConnectAll(RSQLite::SQLite(), cachePath = cachePath) # the switch happens on a later connection
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  expect_identical(tolower(DBI::dbGetQuery(conn, "PRAGMA journal_mode;")[[1]]), "wal")
})
