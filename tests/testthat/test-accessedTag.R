## A cache hit records when the entry was last used. That is one `accessed` tag per entry, updated in
## place. It used to be a new row on every hit, so a heavily reused entry's tag file grew without
## limit and every hit rewrote all of it while holding the tag lock.

accessedRows <- function(cachePath, cacheId) {
  tags <- loadFile(CacheDBFileSingle(cachePath = cachePath, cacheId = cacheId), cacheId = cacheId,
                   cachePath = cachePath, drv = NULL, conn = NULL)
  tags[tagKey == "accessed"]
}

test_that("many Cache() hits leave one accessed row, holding the latest time", {
  testInit(opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = FALSE))
  Cache(rnorm, 3, cachePath = tmpCache)
  cacheId <- gsub("\\..*$", "", dir(CacheStorageDir(tmpCache), pattern = "\\.(qs2|rds|qs)$")[1])
  atCreation <- accessedRows(tmpCache, cacheId)$tagValue
  for (i in 1:5) {
    Sys.sleep(0.02)
    Cache(rnorm, 3, cachePath = tmpCache)
  }
  acc <- accessedRows(tmpCache, cacheId)
  expect_identical(NROW(acc), 1L)
  expect_gt(acc$tagValue, atCreation) # later than at creation
  Sys.sleep(0.02)
  Cache(rnorm, 3, cachePath = tmpCache)
  expect_gt(accessedRows(tmpCache, cacheId)$tagValue, acc$tagValue)
})

test_that("a tag file with many accessed rows is compacted to one on the next hit", {
  testInit(opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = FALSE))
  Cache(rnorm, 3, cachePath = tmpCache)
  cacheId <- gsub("\\..*$", "", dir(CacheStorageDir(tmpCache), pattern = "\\.(qs2|rds|qs)$")[1])
  for (i in 1:50) # what the old behaviour left behind
    .addTagsRepo(cacheId, tmpCache, tagKey = "accessed", tagValue = sysTimeForCacheToChar(Sys.time() - 1000 + i))
  other <- loadFile(CacheDBFileSingle(cachePath = tmpCache, cacheId = cacheId), cacheId = cacheId,
                    cachePath = tmpCache, drv = NULL, conn = NULL)
  expect_gt(NROW(other[tagKey == "accessed"]), 50L)
  nOther <- NROW(other[tagKey != "accessed"])
  Cache(rnorm, 3, cachePath = tmpCache)
  expect_identical(NROW(accessedRows(tmpCache, cacheId)), 1L)
  tags <- loadFile(CacheDBFileSingle(cachePath = tmpCache, cacheId = cacheId), cacheId = cacheId,
                   cachePath = tmpCache, drv = NULL, conn = NULL)
  expect_identical(NROW(tags[tagKey != "accessed"]), nOther) # the other tags are untouched
})

test_that("a Cache() hit updates the accessed tag in the DBI backend without adding a row", {
  skip_if_not_installed("RSQLite")
  testInit(opts = list(reproducible.useMemoise = FALSE, reproducible.useDBI = TRUE))
  Cache(rnorm, 3, cachePath = tmpCache)
  n <- function() NROW(showCache(tmpCache, verbose = -2)[tagKey == "accessed"])
  expect_identical(n(), 1L)
  for (i in 1:3) Cache(rnorm, 3, cachePath = tmpCache)
  expect_identical(n(), 1L)
})

test_that("withLockFile(exclusive = FALSE): two readers hold the tag lock together; a writer waits", {
  skip_on_cran()
  skip_on_os("windows") # parallel::mcparallel() forks, which Windows cannot do
  skip_if_not_installed("parallel")
  testInit()
  lf <- CacheTagLockFile(tmpCache, "abc")
  flag <- paste0(lf, ".held")
  job <- parallel::mcparallel({
    withLockFile(lf, { file.create(flag); Sys.sleep(20) }, exclusive = FALSE)
  }, silent = TRUE)
  on.exit(tools::pskill(job$pid), add = TRUE)
  for (i in 1:200) if (file.exists(flag)) break else Sys.sleep(0.05)
  skip_if_not(file.exists(flag), "the background process did not get the lock")
  held <- NULL
  expect_no_error(withLockFile(lf, held <- acquireLockFile(lf, timeout = 0, exclusive = FALSE), exclusive = FALSE))
  expect_false(is.null(held)) # a second shared lock, while the other process holds one
  releaseLockFile(held)
  expect_null(acquireLockFile(lf, timeout = 0)) # exclusive waits
})
