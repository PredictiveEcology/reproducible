## A ~6 kB COG hosted with the other fixtures, standing in for the 215 MB SCANFI
## tif on ftp.maps.canada.ca -- a third-party federal server whose intermittent
## unavailability is the same class of failure that got this package archived
## from CRAN. See theCOGUrl in helper-allEqual.R.
templateURL <- theCOGUrl

# Small polygon in BC in geographic coordinates
studyAreaBC <- function() {
  terra::vect(
    matrix(c(-122, 50.95, -121.95, 50.95, -121.95, 51, -122, 51, -122, 50.95), ncol = 2, byrow = TRUE),
    type = "polygons", crs = "EPSG:4326"
  )
}

test_that("prepInputsCOG returns NULL for invalid pre-conditions", {
  skip_if_not_installed("terra")

  expect_identical(prepInputsCOG(NULL,        cropTo = studyAreaBC()), "NULL")
  expect_identical(prepInputsCOG("not-a-url", cropTo = studyAreaBC()), "NULL")
  expect_identical(prepInputsCOG(templateURL),                         "NULL") # no to/cropTo/maskTo

  # Non-GeoTiff URLs (archives etc.) must short-circuit before any /vsicurl/ read.
  expect_identical(
    prepInputsCOG("https://geodata.ucdavis.edu/geodata/elv/CAN_elv_msk.zip",
                  cropTo = studyAreaBC()),
    "NULL"
  )
  expect_identical(
    prepInputsCOG("https://example.com/data.tar.gz", cropTo = studyAreaBC()),
    "NULL"
  )
  # Query/fragment after a .tif must still be recognized as a tif.
  expect_identical(
    prepInputsCOG("https://example.com/x.zip?foo=bar", cropTo = studyAreaBC()),
    "NULL"
  )
})

test_that("prepInputsCOG returns a windowed SpatRaster for the SCANFI tif", {
  skip_on_cran()
  testInit("terra", needInternet = TRUE, verbose = FALSE)

  result <- skip_if_transient_stream_warnings(
    prepInputsCOG(templateURL, cropTo = studyAreaBC())
  )

  ## prepInputsCOG() hides why it returns "NULL" (no message or warning), so a network failure
  ## cannot be told from a regression by what it says. Ask GDAL directly: skip only when the COG
  ## itself cannot be opened from here; if it opens and the function still gave "NULL", fail.
  if (identical(result, "NULL") &&
      is.null(tryCatch(terra::rast(paste0("/vsicurl/", templateURL)), error = function(e) NULL)))
    skip("the remote COG cannot be opened from here (transient upstream error)")
  expect_true(.isSpatRaster(result))
  expect_gt(terra::ncell(result), 0L)
})

test_that("prepInputsCOG stops when `to` does not overlap the remote raster", {
  ## it returned "NULL", so prepInputs() downloaded the whole file (6.5 GB for a SCANFI v2
  ## layer) and only then found nothing to crop to
  skip_on_cran()
  testInit("terra", needInternet = TRUE, verbose = FALSE)
  if (is.null(tryCatch(terra::rast(paste0("/vsicurl/", templateURL)), error = function(e) NULL)))
    skip("the remote COG cannot be opened from here (transient upstream error)")
  ## a small polygon in central Africa, far outside the fixture's BC extent
  africa <- terra::vect(
    matrix(c(20, 0, 20.05, 0, 20.05, 0.05, 20, 0.05, 20, 0), ncol = 2, byrow = TRUE),
    type = "polygons", crs = "EPSG:4326"
  )
  expect_error(prepInputsCOG(templateURL, cropTo = africa), .message$cogNoOverlapTxt, fixed = TRUE)
})

test_that("a point `to` inside the remote raster is not taken as no overlap", {
  ## terra::intersect() returns NULL for a zero-area extent, which stopped this
  skip_on_cran()
  testInit("terra", needInternet = TRUE, verbose = FALSE)
  if (is.null(tryCatch(terra::rast(paste0("/vsicurl/", templateURL)), error = function(e) NULL)))
    skip("the remote COG cannot be opened from here (transient upstream error)")
  pt <- terra::vect(matrix(c(-121.975, 50.975), ncol = 2), crs = "EPSG:4326")
  expect_no_error(suppressMessages(prepInputsCOG(templateURL, cropTo = pt)))
})

test_that(".projectedExtent covers every cell, a pole inside `to`, and refuses a global `to`", {
  skip_if_not_installed("terra")
  cornersExt <- function(r, crs) { # project every cell corner: the exact answer
    e <- as.vector(terra::ext(r))
    xy <- as.matrix(expand.grid(seq(e[1], e[2], length.out = terra::ncol(r) + 1),
                                seq(e[3], e[4], length.out = terra::nrow(r) + 1)))
    as.vector(terra::ext(terra::project(xy, terra::crs(r), crs)))
  }
  covers <- function(a, b) a[1] <= b[1] && a[2] >= b[2] && a[3] <= b[3] && a[4] >= b[4]
  ## curved edges: lon/lat into Canada's Lambert conformal conic
  r <- terra::rast(xmin = -170, xmax = -40, ymin = 35, ymax = 85, resolution = 0.5, crs = "EPSG:4326")
  expect_true(covers(as.vector(.projectedExtent(r, "EPSG:3978")), cornersExt(r, "EPSG:3978")))
  ## the North Pole inside `to`: the edges alone reach only 71.7 degrees north
  polar <- terra::rast(xmin = -2e6, xmax = 2e6, ymin = -2e6, ymax = 2e6, resolution = 20000, crs = "EPSG:3413")
  e <- unname(as.vector(.projectedExtent(polar, "EPSG:4326")))
  expect_equal(e[c(1, 2, 4)], c(-180, 180, 90), tolerance = 1e-6)
  ## the whole globe has no extent in a conic projection: error, so the caller falls back
  world <- terra::rast(xmin = -180, xmax = 180, ymin = -90, ymax = 90, resolution = 1, crs = "EPSG:4326")
  expect_error(.projectedExtent(world, "EPSG:3978"), "no position")
})

test_that("prepInputs COG fast-path works with cropTo/maskTo (stays in native CRS)", {
  skip_on_cran()
  testInit("terra", needInternet = TRUE, verbose = FALSE)

  result <- skip_if_transient_stream_warnings(
    prepInputs(url = templateURL, cropTo = studyAreaBC(), maskTo = studyAreaBC(),
               destinationPath = tmpdir)
  )

  expect_true(.isSpatRaster(result))
  expect_gt(terra::ncell(result), 0L)
})

test_that("a user agent the user set goes to GDAL for the COG read; the default does not", {
  withr::local_options(reproducible.useragent = "Mozilla/5.0 test")
  expect_identical(.cogGdalOpts()[["GDAL_HTTP_USERAGENT"]], "Mozilla/5.0 test")
  withr::local_options(reproducible.useragent = .defaultUserAgent)
  expect_false("GDAL_HTTP_USERAGENT" %in% names(.cogGdalOpts()))
  withr::local_options(reproducible.useragent = NULL)
  expect_false("GDAL_HTTP_USERAGENT" %in% names(.cogGdalOpts()))
})
