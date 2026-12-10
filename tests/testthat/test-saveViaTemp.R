test_that("saveViaTemp: a failed write leaves the previous file and no temporary files", {
  d <- withr::local_tempdir()
  f <- file.path(d, "x.rds")
  saveViaTemp(1:3, f)
  expect_error(saveViaTemp(4:6, f, writer = function(x, file) {
    saveRDS(x, file)
    stop("died midway")
  }), "died midway")
  expect_identical(readRDS(f), 1:3)
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), "x.rds")
})

test_that("saveViaTemp: the target is complete when the writer is done; the temporary file has its name, in a hidden folder beside it", {
  d <- withr::local_tempdir()
  f <- file.path(d, "x.csv")
  seen <- NULL
  saveViaTemp(c("a", "1"), f, writer = function(x, file) {
    seen <<- file
    expect_false(file.exists(f))
    expect_identical(basename(file), basename(f))
    expect_identical(dirname(dirname(file)), dirname(f))
    expect_true(startsWith(basename(dirname(file)), "."))
    writeLines(x, file)
  })
  expect_false(file.exists(seen))
  expect_identical(readLines(f), c("a", "1"))
})

test_that("saveViaTemp: the temporary path is not much longer than the target, for Windows' path limit", {
  ## CRAN's Windows check failed (file(con, "w"): cannot open the connection) when a sidecar
  ## name of 81 characters appeared twice in the temporary path, making it 265 characters long.
  d <- withr::local_tempdir()
  f <- file.path(d, paste0(".", strrep("a", 80), ".hash"))
  seen <- NULL
  saveViaTemp("x", f, writer = function(x, file) {
    seen <<- file
    writeLines(x, file)
  })
  expect_lt(nchar(seen) - nchar(f), 30)
  expect_identical(readLines(f), "x")
})

test_that("saveViaTemp: files made beside the temporary file are moved with it", {
  d <- withr::local_tempdir()
  f <- file.path(d, "y.tif")
  saveViaTemp("a", f, writer = function(x, file) {
    writeLines(x, file)
    writeLines("b", paste0(file, ".aux.xml"))
  })
  expect_identical(sort(list.files(d, all.files = TRUE, no.. = TRUE)), c("y.tif", "y.tif.aux.xml"))
  expect_identical(readLines(file.path(d, "y.tif.aux.xml")), "b")
})

test_that("saveViaTemp: folder and file names with regex characters work", {
  d <- file.path(withr::local_tempdir(), "a+b (1)")
  dir.create(d)
  f <- file.path(d, "z[1].rds")
  saveViaTemp(1, f)
  expect_identical(readRDS(f), 1)
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), "z[1].rds")
})

test_that("saveViaTemp: the save function comes from the extension", {
  d <- withr::local_tempdir()
  x <- data.frame(a = 1:3, b = c("x", "y", "z"))
  saveViaTemp(x, file.path(d, "x.rds"))
  expect_identical(readRDS(file.path(d, "x.rds")), x)
  skip_if_not_installed("qs2")
  saveViaTemp(x, file.path(d, "x.qs2"))
  expect_identical(qs2::qs_read(file.path(d, "x.qs2")), x)
  skip_if_not_installed("data.table")
  saveViaTemp(data.table::as.data.table(x), file.path(d, "x.csv"))
  expect_identical(data.table::fread(file.path(d, "x.csv"))$a, 1:3)
  saveViaTemp(x, file.path(d, "x2.csv")) # a data.frame, not spatial
  expect_identical(data.table::fread(file.path(d, "x2.csv"))$b, x$b)
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), c("x.csv", "x.qs2", "x.rds", "x2.csv"))
})

test_that("saveViaTemp: a raster takes ... and is returned re-opened from the final file", {
  skip_if_not_installed("terra")
  d <- withr::local_tempdir()
  f <- file.path(d, "r.tif")
  r <- terra::rast(nrows = 5, ncols = 5, vals = 1:25)
  out <- saveViaTemp(r, f, datatype = "INT2U")
  expect_s4_class(out, "SpatRaster")
  expect_identical(normPath(terra::sources(out)), normPath(f))
  expect_identical(terra::datatype(out), "INT2U")
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), "r.tif")
})

test_that("saveViaTemp: vectors go to gpkg and shp by class, with the file's layer name", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  d <- withr::local_tempdir()
  v <- terra::vect(cbind(1:3, 1:3), crs = "EPSG:4326")
  v$id <- 1:3
  for (ext in c("gpkg", "shp")) {
    f <- file.path(d, paste0("pts.", ext))
    out <- saveViaTemp(v, f)
    expect_s4_class(out, "SpatVector")
    expect_equal(terra::vect(f)$id, 1:3)
    f2 <- file.path(d, paste0("ptsf.", ext))
    saveViaTemp(sf::st_as_sf(v), f2)
    expect_equal(NROW(sf::st_read(f2, quiet = TRUE)), 3L)
    expect_identical(sf::st_layers(f2)$name, "ptsf")
  }
  expect_true(all(file.exists(file.path(d, c("pts.shx", "pts.dbf", "ptsf.shx")))))
  expect_false(any(startsWith(list.files(d, all.files = TRUE, no.. = TRUE), ".")))
})

test_that("saveViaTemp: an unknown extension without a writer is an error and leaves nothing", {
  d <- withr::local_tempdir()
  expect_error(saveViaTemp(1, file.path(d, "x.nonsuch")), "no save function")
  expect_length(list.files(d, all.files = TRUE, no.. = TRUE), 0L)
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

test_that("saveViaTemp: a file with no extension keeps its name", {
  d <- withr::local_tempdir()
  saveViaTemp("k", file.path(d, "ad7dc9c473d0be8e"), writer = writeLines)
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), "ad7dc9c473d0be8e")
})

## A save listed the whole folder of `path` to find what the writer made: 20 s per save in a cache
## folder of 2.3 million files on GPFS, three saves per Cache() hit, all under the entry's lock.
test_that("saveViaTemp: what the writer made is found without listing the target's folder", {
  d <- withr::local_tempdir()
  f <- file.path(d, "x.rds")
  file.create(file.path(d, paste0("other", 1:3, ".rds")))
  saveViaTemp(1:3, f, writer = function(x, file) {
    ## the temporary file is alone in its folder, so listing that folder finds all of the save
    expect_length(list.files(dirname(file), all.files = TRUE, no.. = TRUE), 0L)
    saveRDS(x, file)
  })
  expect_identical(readRDS(f), 1:3)
  expect_identical(list.files(d, all.files = TRUE, no.. = TRUE), c(paste0("other", 1:3, ".rds"), "x.rds"))
})
