## With useCache = FALSE, Cache() hands the work to skipCache(). That function decided how to run
## the work from `usesDots` alone: TRUE meant "Cache(fn, args...)", so it called FUN(...). But
## `usesDots` is a heuristic on the call's arguments, and any argument Cache() does not have --
## a typo such as `.omitArgs = ` for `omitArgs = ` -- turns it on for the Cache(fn(args)) and
## fn(args) |> Cache() forms too, where `FUN` is already the call's value. The bypass then
## called that value as a function: 'could not find function "FUN"'. With caching on the same
## call worked (the stray argument was ignored), which is why this only surfaced once
## module-internal caching was switched off for a campaign (spades.useCache = "eventsOnly").

test_that("useCache = FALSE with an argument Cache() does not have still evaluates the call", {
  testInit(opts = list(reproducible.useCache = FALSE, reproducible.useMemoise = FALSE))
  f <- function(x, k = 1) x * k

  ## the call forms modules use, each with a stray argument
  expect_identical(Cache(f(2), .omitArgs = "x"), 2)
  expect_identical(f(2) |> Cache(.omitArgs = "x"), 2)
  expect_identical(Map(f = f, 1:3) |> Cache(.omitArgs = "x", .functionName = "m"), Map(f = f, 1:3))
  expect_identical(Cache(Map(f = f, x = 1:2, MoreArgs = list(k = 2)), .omitArgs = "x"),
                   Map(f = f, x = 1:2, MoreArgs = list(k = 2)))

  ## the function form, which really does take the dots, is unchanged
  expect_identical(Cache(f, 2, k = 3), 6)
  expect_identical(Cache(f, 2), 2)

  ## and nothing was written
  expect_identical(NROW(showCache(tmpCache, verbose = -2)), 0L)
})

test_that("useCache = TRUE is unchanged by the bypass fix", {
  testInit(opts = list(reproducible.useMemoise = FALSE))
  f <- function(x, k = 1) x * k
  ## cached values carry the cache attributes; c() drops them (keeping names)
  expect_equal(c(Cache(f(2), .omitArgs = "x", cachePath = tmpCache)), 2)
  expect_equal(c(Map(f = f, 1:3) |> Cache(.omitArgs = "x", cachePath = tmpCache)), Map(f = f, 1:3))
  expect_equal(c(Cache(f, 2, k = 3, cachePath = tmpCache)), 6)
  expect_gt(NROW(showCache(tmpCache, verbose = -2)), 0L)
})

## Cache(fn), a function with no arguments, calls fn() when caching is on. With useCache = FALSE
## skipCache() returned fn itself, so .testForArchiveExtract() got a function instead of the path
## to 7z, and prepInputs() could not read any archive over 2 GB (#713).
test_that("Cache calls a function named with no arguments, and returns a call's value as it is, with or without caching (#713)", {
  testInit(opts = list(reproducible.useMemoise = FALSE))
  f <- function() 42
  factory <- function() function() "made"

  forms <- function() list(
    bare = Cache(f, userTags = "a", cachePath = tmpCache),
    ns = Cache(base::Sys.getpid, cachePath = tmpCache),
    nsInternal = Cache(reproducible:::.archiveExtractBinary, cachePath = tmpCache),
    dollar = Cache(lst$fn, cachePath = tmpCache),
    sqBr = Cache(lst[["fn"]], cachePath = tmpCache),
    ## a call whose value is a function: that value, not called
    factory = Cache(factory(), cachePath = tmpCache)
  )
  lst <- list(fn = function() 7)
  on <- lapply(forms(), function(x) { attributes(x) <- NULL; x })
  onAgain <- forms() # the second time, from the cache
  withr::with_options(list(reproducible.useCache = FALSE), off <- forms())

  expect_identical(off$bare, 42)
  expect_identical(off$ns, Sys.getpid())
  expect_identical(off$nsInternal, .archiveExtractBinary())
  expect_true(is.function(off$factory))
  expect_identical(off$factory(), "made")
  expect_identical(off$dollar, 7)
  expect_identical(off$sqBr, 7)
  ## the same results as with caching on, first run and from the cache
  for (nm in c("bare", "ns", "dollar", "sqBr")) {
    expect_identical(off[[nm]], on[[nm]], info = nm)
    expect_identical(off[[nm]], c(onAgain[[nm]]), info = nm)
  }
  for (res in list(on$factory, onAgain$factory)) {
    expect_true(is.function(res))
    expect_identical(res(), "made")
  }
})
