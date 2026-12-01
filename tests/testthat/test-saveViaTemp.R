test_that("saveViaTemp: a failed write leaves the previous file and no temporary files", {
  d <- withr::local_tempdir()
  f <- file.path(d, "x.rds")
  saveRDS(1:3, f)
  expect_error(saveViaTemp(f, function(tmp) {
    saveRDS(4:6, tmp)
    stop("died midway")
  }), "died midway")
  expect_identical(readRDS(f), 1:3)
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), "x.rds")
})

test_that("saveViaTemp: the target is complete when the writer is done, and keeps its extension in the temp name", {
  d <- withr::local_tempdir()
  f <- file.path(d, "x.csv")
  seen <- NULL
  saveViaTemp(f, function(tmp) {
    seen <<- tmp
    expect_false(file.exists(f))
    expect_identical(tools::file_ext(tmp), "csv")
    expect_identical(dirname(tmp), dirname(f))
    expect_true(startsWith(basename(tmp), "."))
    writeLines(c("a", "1"), tmp)
  })
  expect_false(file.exists(seen))
  expect_identical(readLines(f), c("a", "1"))
})

test_that("saveViaTemp: sidecars written beside the temporary file are renamed with it", {
  d <- withr::local_tempdir()
  f <- file.path(d, "y.tif")
  saveViaTemp(f, function(tmp) {
    writeLines("a", tmp)
    writeLines("b", paste0(tmp, ".aux.xml"))
  })
  expect_identical(sort(list.files(d, all.files = TRUE, no.. = TRUE)), c("y.tif", "y.tif.aux.xml"))
  expect_identical(readLines(file.path(d, "y.tif.aux.xml")), "b")
})

test_that("saveViaTemp: a file in a folder with regex characters in its name is placed", {
  d <- file.path(withr::local_tempdir(), "a+b (1)")
  dir.create(d)
  f <- file.path(d, "z[1].rds")
  saveViaTemp(f, function(tmp) saveRDS(1, tmp))
  expect_identical(readRDS(f), 1)
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), "z[1].rds")
})

test_that("writeTo: a failed raster write leaves the earlier file and no temporary files", {
  skip_if_not_installed("terra")
  d <- withr::local_tempdir()
  f <- file.path(d, "r.tif")
  r <- terra::rast(nrows = 5, ncols = 5, vals = 1:25)
  writeTo(r, f, overwrite = TRUE)
  ## a raster whose source disappeared fails while it is being written
  g <- file.path(withr::local_tempdir(), "gone.tif")
  terra::writeRaster(r * 2, g)
  gone <- terra::rast(g)
  unlink(g)
  expect_error(writeTo(gone, f, overwrite = TRUE))
  expect_equal(terra::values(terra::rast(f))[, 1], 1:25)
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), "r.tif")
})

test_that("writeTo: the SpatRaster returned is backed by the final file", {
  skip_if_not_installed("terra")
  d <- withr::local_tempdir()
  f <- file.path(d, "r.tif")
  r <- terra::rast(nrows = 5, ncols = 5, vals = 1:25)
  out <- writeTo(r, f)
  expect_identical(normPath(terra::sources(out)), normPath(f))
  out2 <- writeTo(r * 2, f, overwrite = TRUE)
  expect_identical(normPath(terra::sources(out2)), normPath(f))
  expect_equal(terra::values(out2)[, 1], 2 * (1:25))
  expect_error(writeTo(r, f, overwrite = FALSE), "already exists")
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), "r.tif")
})

test_that("writeTo: shapefile and gpkg round trips keep the file and layer names, and all sidecars", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  d <- withr::local_tempdir()
  v <- terra::vect(cbind(c(1, 2, 3), c(1, 2, 3)), crs = "EPSG:4326")
  v$id <- 1:3
  for (ext in c("shp", "gpkg")) {
    f <- file.path(d, paste0("pts.", ext))
    writeTo(v, f)
    expect_equal(terra::vect(f)$id, 1:3)
    expect_false(any(startsWith(list.files(d, all.files = TRUE, no.. = TRUE), ".")))
    writeTo(v[1:2], f, overwrite = TRUE)
    expect_equal(terra::vect(f)$id, 1:2)
    expect_identical(sf::st_layers(f)$name, "pts")
    s <- sf::st_as_sf(v[1:3])
    writeTo(s, f, overwrite = TRUE)
    expect_equal(NROW(sf::st_read(f, quiet = TRUE)), 3L)
    expect_identical(sf::st_layers(f)$name, "pts")
  }
  expect_true(all(file.exists(file.path(d, c("pts.shx", "pts.dbf")))))
  expect_false(any(startsWith(list.files(d, all.files = TRUE, no.. = TRUE), ".")))
})

test_that("writeChecksumsTable: a failed write keeps the previous CHECKSUMS.txt and leaves no temporary files", {
  d <- withr::local_tempdir()
  csf <- file.path(d, "CHECKSUMS.txt")
  good <- data.frame(file = "a.tif", checksum = "abc", filesize = 1, algorithm = "xxhash64")
  writeChecksumsTable(good, csf, dots = list())
  before <- readLines(csf)
  bad <- data.frame(file = "b.tif", checksum = "def", filesize = 2, algorithm = "xxhash64")
  expect_error(writeChecksumsTable(bad, csf, dots = list(nonexistentArg = 1)))
  expect_identical(readLines(csf), before)
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), "CHECKSUMS.txt")
  ## append starts from the current file
  writeChecksumsTable(bad, csf, dots = list(append = TRUE))
  expect_length(readLines(csf), length(before) + 1L)
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), "CHECKSUMS.txt")
})
