## postProcessTo(to = <a CRS>) with the ways a CRS is commonly written

test_that("a WGS 84 based CRS, or an upper-case EPSG code, is accepted as `to`", {
  skip_if_not_installed("terra")
  v <- terra::vect(terra::ext(-123, -122, 49, 50), crs = "EPSG:4326")
  ## the WKT of WGS 84 and its projections has ENSEMBLE, not DATUM; this stopped with
  ## "to must be a Raster*, Spat*, sf or Spatial object"
  for (crs in list(terra::crs("EPSG:32610"), "EPSG:32610", "epsg:32610")) {
    out <- postProcessTo(v, to = crs, verbose = -2)
    expect_true(terra::same.crs(out, "EPSG:32610"))
  }
  out <- postProcessTo(v, to = terra::crs("EPSG:3978"), verbose = -2) # NAD83: DATUM
  expect_true(terra::same.crs(out, "EPSG:3978"))
})
