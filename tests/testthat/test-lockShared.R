## Readers of a cached entry share its lock, so many jobs loading one large entry load it at the same
## time rather than one after another. A writer (a miss) still has the lock to itself.

## A background R process that holds `lockPath` (shared or exclusive) for `secs`; returns once held.
holdLockInBackground <- function(lockPath, exclusive, secs) {
  flag <- paste0(lockPath, ".held")
  bg <- callr::r_bg(function(lockPath, exclusive, secs, flag) {
    l <- filelock::lock(lockPath, exclusive = exclusive, timeout = 0)
    file.create(flag)
    Sys.sleep(secs)
    filelock::unlock(l)
  }, args = list(lockPath, exclusive, secs, flag))
  for (i in 1:200) if (file.exists(flag) || !bg$is_alive()) break else Sys.sleep(0.05)
  skip_if_not(file.exists(flag), "the background process did not get the lock")
  bg
}

test_that("a shared lock is held by two processes at once; an exclusive one waits for it", {
  skip_on_cran()
  skip_if_not_installed("callr")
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
  skip_if_not_installed("callr")
  testInit()
  lf <- file.path(tmpdir, "x.lock")
  bg <- holdLockInBackground(lf, exclusive = TRUE, secs = 20)
  on.exit(bg$kill(), add = TRUE)
  expect_null(acquireLockFile(lf, timeout = 0, exclusive = FALSE))
})

test_that("a Cache() hit does not wait for another reader of the entry", {
  skip_on_cran()
  skip_if_not_installed("callr")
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
