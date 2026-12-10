test_that("test data.table caching", {
  testInit("data.table")

  # make sure that .robustDigest does not include the cache-added attributes
  c1 <- Cache(rnorm, 11, cachePath = tmpCache)
  c1a <- .robustDigest(c1)

  c1 <- Cache(rnorm, 11, cachePath = tmpCache)
  c1b <- .robustDigest(c1)
  expect_true(identical(c1a, c1b)) # failed pre reproducible 0.2.4.9000

  # This was wrong on with .robustDigest with no data.frame method -- this fails previous version
  a <- list(data.table(a = LETTERS, b = letters, c = letters, d = letters, e = letters))
  b <- list(data.table(a = rep(LETTERS, 2), b = rep(letters, 2), c = rep(letters, 2), d = rep(letters, 2), e = rep(letters, 2)))
  aC <- CacheDigest(a)
  bC <- CacheDigest(b)
  expect_false(identical(aC, bC))
})

test_that("test ALTREP integers", {
  testInit(.qs2Format, opts = list(reproducible.cacheSaveFormat = .qs2Format,
                             reproducible.cacheSpeed = "fast"))

  for (i in .cacheSaveFormats) {
    if (.requireNamespace(i)) {
      for (s in c("slow", "fast")) {
      withr::local_options(reproducible.cacheSaveFormat = i,
                           reproducible.cacheSpeed = s)
      a <- 1991:20200
      aDig <- .robustDigest(a)
      tf <- tempfile(fileext = i);
      if (identical(i, .rdsFormat)) {
        saveRDS(a, file = tf);
        b <- readRDS(tf)
      } else if (i %in% c(.qs2Format, .qsFormat)) {
        fek <- .fileExtsKnown()
        funSave <- fek$saveFun[fek$extension == i]
        funSave <- eval(parse(text = funSave))
        funRead <- fek$fun[fek$extension == i]
        funRead <- eval(parse(text = funRead))
        funSave(a, file = tf);
        b <- funRead(tf)
      } else {

      }
      bDig <- .robustDigest(b)
      expect_true(identical(aDig, bDig))
      withr::deferred_run()
      }
    }

  }
})

test_that(".robustDigest realizes deferred-string ALTREP for a stable cross-platform digest (v4)", {
  withr::local_options(reproducible.digestVersion = 4L)
  ## A character vector must digest identically whether it is a plain STRSXP or a
  ## deferred-string ALTREP. A deferred string serializes differently from its
  ## realized form -- and differently across R versions/platforms -- which is what
  ## split .inputObjects cacheIds between Linux and Windows. The fix realizes it via
  ## `object[]`; it is a no-op for an already-materialized vector (so existing
  ## cacheIds are unchanged). On platforms that don't create the ALTREP these are
  ## already identical; the invariant must hold everywhere.
  x <- c("alpha", ".useCache", "beta", "gamma")
  expect_identical(.robustDigest(x), .robustDigest(x[]))
  ## same content nested in a data.frame column (the parameter-table path)
  df1 <- data.frame(p = x, stringsAsFactors = FALSE)
  df2 <- df1; df2$p <- df2$p[]
  expect_identical(.robustDigest(df1), .robustDigest(df2))
})

test_that(".robustDigest of a file-backed SpatRaster depends on which bands its layers read", {
  skip_if_not_installed("terra")
  ## Two subsets of one file, given the same layer names, used to digest the same: the digest
  ## had the file, the dimensions and the names, but not which bands the layers read. A cached
  ## call that took either one returned the other's result (e.g. resampled hindcast years).
  tf <- withr::local_tempfile(fileext = ".tif")
  terra::writeRaster(terra::rast(nrows = 2, ncols = 2, nlyrs = 2, vals = 1:8), tf)
  r <- terra::rast(tf)
  a <- terra::subset(r, c(1, 1, 2))
  b <- terra::subset(r, c(2, 2, 1))
  names(a) <- names(b) <- paste0("year", 1:3)
  expect_false(identical(terra::values(a), terra::values(b)))
  expect_false(identical(.robustDigest(a), .robustDigest(b)))

  ## a reordering of a whole file, under the file's own layer names
  ro <- terra::subset(r, 2:1)
  names(ro) <- names(r)
  expect_false(identical(.robustDigest(ro), .robustDigest(r)))

  ## the same two files, split differently: layers 1-2 of the first and 1 of the second, against
  ## 1 of the first and 1-2 of the second
  tf2 <- withr::local_tempfile(fileext = ".tif")
  terra::writeRaster(terra::rast(nrows = 2, ncols = 2, nlyrs = 2, vals = 11:18), tf2)
  r2 <- terra::rast(tf2)
  x <- c(terra::subset(r, 1:2), terra::subset(r2, 1))
  y <- c(terra::subset(r, 1), terra::subset(r2, 1:2))
  names(x) <- names(y) <- paste0("L", 1:3)
  expect_false(identical(.robustDigest(x), .robustDigest(y)))

  ## every band of each file, in order, digests as the files themselves, however it was made
  expect_identical(.robustDigest(terra::subset(r, 1:2)), .robustDigest(r))
  both <- c(r, r2)
  stacked <- terra::rast(c(tf, tf2))
  names(both) <- names(stacked) <- paste0("L", 1:4)
  expect_identical(.robustDigest(both), .robustDigest(stacked))
})
