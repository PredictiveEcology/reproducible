## CacheGeoLedger() / CacheGeoRead() / CacheGeoWrite() and CacheGeo() on top of them.
## Everything here runs without Google credentials: the shared-disk remote is a folder.

test_that("CacheGeoLedger describes a ledger and does no I/O", {
  dPath <- file.path(tempfile("noIO"), "never")
  remote <- file.path(tempfile("noIORemote"), "never")
  led <- CacheGeoLedger("toy.rds", remote = remote, destinationPath = dPath, key = "polygonID")
  expect_s3_class(led, "CacheGeoLedger")
  expect_false(dir.exists(dPath))
  expect_false(dir.exists(remote))
  expect_output(print(led), "toy.rds")
})

test_that("CacheGeoRead match = intersects / covers / within on three polygons", {
  testInit(c("sf", "terra"))
  led <- newToyLedger(checkPath(tempdir2(), create = TRUE))
  ids <- function(...) sort(CacheGeoRead(led, ..., verbose = 0)$polygonID)

  ## intersects: every row overlapping the area, including the ones that do not cover it
  expect_identical(ids(toyArea(2, 8)), "P1")
  expect_identical(ids(toyArea(5, 15)), c("P1", "P2"))
  expect_identical(ids(toyArea(5, 35)), c("P1", "P2", "P3"))
  ## a row that only touches the area along an edge is not an overlap
  expect_identical(ids(toyArea(20, 25)), character(0))

  ## covers: rows are returned only when their union covers the area
  expect_identical(ids(toyArea(2, 8), match = "covers"), "P1")
  expect_identical(ids(toyArea(5, 15), match = "covers"), c("P1", "P2"))
  expect_identical(ids(toyArea(5, 35), match = "covers"), character(0)) # the gap 20-30 km

  ## within: rows lying inside the area
  expect_identical(ids(toyArea(2, 8), match = "within"), character(0))
  expect_identical(ids(toyArea(-5, 25, -5, 15), match = "within"), c("P1", "P2"))
  expect_identical(ids(toyArea(-5, 45, -5, 15), match = "within"), c("P1", "P2", "P3"))

  ## area = NULL is the whole ledger, and has to be asked for
  expect_identical(sort(CacheGeoRead(led, area = NULL, verbose = 0)$polygonID), c("P1", "P2", "P3"))
  expect_error(CacheGeoRead(led, verbose = 0), "area")
})

test_that("CacheGeoRead always returns sf, with the list-columns, and 0 rows when nothing matches", {
  testInit(c("sf", "terra"))
  led <- newToyLedger(checkPath(tempdir2(), create = TRUE))
  hit <- CacheGeoRead(led, toyArea(2, 8), verbose = 0)
  expect_s3_class(hit, "sf")
  expect_identical(hit$params[[1]], list(p = "P1"))
  expect_identical(sf::st_crs(hit), sf::st_crs(toyCRS))

  none <- CacheGeoRead(led, toyArea(100, 110), verbose = 0)
  expect_s3_class(none, "sf")
  expect_identical(NROW(none), 0L)
  expect_true(all(c("polygonID", "params") %in% names(none)))

  ## a ledger that does not exist yet is a 0-row sf too
  empty <- CacheGeoLedger("absent.rds", destinationPath = checkPath(tempdir2(), create = TRUE))
  expect_identical(NROW(CacheGeoRead(empty, area = NULL, verbose = 0)), 0L)
})

test_that("CacheGeoRead transforms an area in another CRS; a SpatVector area is accepted", {
  testInit(c("sf", "terra"))
  led <- newToyLedger(checkPath(tempdir2(), create = TRUE))
  areaLonLat <- sf::st_transform(toyArea(2, 8), 4326)
  expect_identical(CacheGeoRead(led, areaLonLat, verbose = 0)$polygonID, "P1")
  expect_identical(CacheGeoRead(led, terra::vect(areaLonLat), verbose = 0)$polygonID, "P1")
  ## the result stays in the ledger's CRS
  expect_identical(sf::st_crs(CacheGeoRead(led, areaLonLat, verbose = 0)), sf::st_crs(toyCRS))
})

test_that("tolerance drops a sliver and names it", {
  testInit(c("sf", "terra"))
  led <- newToyLedger(checkPath(tempdir2(), create = TRUE))
  ## 9.99 to 15 km: only a 10 m strip of P1, but all of the way across P2
  area <- toyArea(9.99, 15)
  expect_identical(sort(CacheGeoRead(led, area, verbose = 0)$polygonID), c("P1", "P2"))
  expect_message(rows <- CacheGeoRead(led, area, tolerance = 50, verbose = 1), "P1")
  expect_identical(rows$polygonID, "P2")

  ## covers: a gap narrower than the tolerance is ignored
  led2 <- newToyLedger(checkPath(tempdir2(), create = TRUE),
                       rows = rbind(toySquare("P1", 0, 10), toySquare("P2", 10.01, 20)))
  expect_identical(NROW(CacheGeoRead(led2, toyArea(5, 15), match = "covers", verbose = 0)), 0L)
  expect_identical(NROW(CacheGeoRead(led2, toyArea(5, 15), match = "covers", tolerance = 50,
                                     verbose = 0)), 2L)
})

test_that("CacheGeoWrite upserts by key and appends on request", {
  testInit(c("sf", "terra"))
  dPath <- checkPath(tempdir2(), create = TRUE)
  led <- newToyLedger(dPath)
  file <- file.path(dPath, "toy.rds")

  CacheGeoWrite(led, toySquare("P2", 10, 20, param = "refit"), verbose = 0)
  all <- readRDS(file)
  expect_identical(sort(all$polygonID), c("P1", "P2", "P3")) # one row per key
  expect_identical(all$params[[which(all$polygonID == "P2")]], list(p = "refit"))
  expect_identical(all$params[[which(all$polygonID == "P1")]], list(p = "P1")) # others untouched

  CacheGeoWrite(led, toySquare("P2", 10, 20, param = "twice"), mode = "append", verbose = 0)
  expect_identical(sum(readRDS(file)$polygonID == "P2"), 2L)

  ## no change, no new file content
  before <- digest::digest(file = file)
  CacheGeoWrite(led, toySquare("P1", 0, 10), verbose = 0)
  expect_identical(digest::digest(file = file), before)

  ## a new column in the new row is kept; the old rows get NA
  newRow <- toySquare("P4", 50, 60)
  newRow$extra <- 7
  CacheGeoWrite(led, newRow, verbose = 0)
  expect_identical(readRDS(file)$extra[readRDS(file)$polygonID == "P4"], 7)
})

test_that("CacheGeoWrite stamps each new row with writtenAt; a rewrite as it was keeps the old stamp", {
  testInit(c("sf", "terra"))
  dPath <- checkPath(tempdir2(), create = TRUE)
  t0 <- Sys.time()
  led <- newToyLedger(dPath)
  file <- file.path(dPath, "toy.rds")
  first <- readRDS(file)
  expect_s3_class(first$writtenAt, "POSIXct")
  expect_false(anyNA(first$writtenAt))
  expect_true(all(first$writtenAt >= t0 - 1))
  expect_true(all(first$writtenAt <= file.mtime(file) + 1)) # no row written after its file

  Sys.sleep(1.1)
  CacheGeoWrite(led, toySquare("P2", 10, 20, param = "refit"), verbose = 0)
  after <- readRDS(file)
  stamp <- function(id, x) x$writtenAt[x$polygonID == id]
  expect_gt(stamp("P2", after), stamp("P2", first))          # the refit has a new time
  expect_identical(stamp("P1", after), stamp("P1", first))   # the others keep theirs

  ## a stamp given with the rows is replaced by the write time
  given <- toySquare("P4", 50, 60)
  given$writtenAt <- as.POSIXct("2000-01-01", tz = "UTC")
  CacheGeoWrite(led, given, verbose = 0)
  expect_gt(stamp("P4", readRDS(file)), as.POSIXct("2001-01-01", tz = "UTC"))

  ## rows written before the stamp existed read back with NA
  old <- readRDS(file)
  old$writtenAt <- NULL
  saveRDS(old, file)
  CacheGeoWrite(led, toySquare("P5", 70, 80), verbose = 0)
  x <- readRDS(file)
  expect_true(all(is.na(x$writtenAt[x$polygonID != "P5"])))
  expect_false(is.na(stamp("P5", x)))
})

test_that("a ledger with no key replaces a row of the same geometry", {
  testInit(c("sf", "terra"))
  dPath <- checkPath(tempdir2(), create = TRUE)
  led <- CacheGeoLedger("nokey.rds", destinationPath = dPath)
  CacheGeoWrite(led, toySquare("P1", 0, 10, param = "a"), verbose = 0)
  CacheGeoWrite(led, toySquare("P1", 0, 10, param = "b"), verbose = 0)
  CacheGeoWrite(led, toySquare("P2", 10, 20, param = "c"), verbose = 0)
  all <- readRDS(file.path(dPath, "nokey.rds"))
  expect_identical(NROW(all), 2L)
  expect_identical(all$params[[1]], list(p = "b"))
})

test_that("CacheGeoRead re-reads when the ledger file changes (md5 keyed)", {
  testInit(c("sf", "terra"))
  dPath <- checkPath(tempdir2(), create = TRUE)
  led <- newToyLedger(dPath, rows = toySquare("P1", 0, 10))
  expect_identical(NROW(CacheGeoRead(led, area = NULL, verbose = 0)), 1L)
  ## another job rewrites the file behind our back, with the same name and the same size class
  df <- as.data.frame(toyRows())
  saveRDS(df, file.path(dPath, "toy.rds"))
  expect_identical(NROW(CacheGeoRead(led, area = NULL, verbose = 0)), 3L)
  df$params[[1]] <- list(p = "changed")
  saveRDS(df, file.path(dPath, "toy.rds"))
  expect_identical(CacheGeoRead(led, toyArea(2, 8), verbose = 0)$params[[1]], list(p = "changed"))
})

test_that("a ledger file with a `crs` column and no crs on the geometry still reads", {
  testInit(c("sf", "terra"))
  dPath <- checkPath(tempdir2(), create = TRUE)
  df <- as.data.frame(toyRows())
  df$geometry <- sf::st_set_crs(sf::st_geometry(toyRows()), NA) # an old file: no crs on the sfc
  df$crs <- I(rep(list(sf::st_crs(toyCRS)), NROW(df)))
  saveRDS(df, file.path(dPath, "old.rds"))
  led <- CacheGeoLedger("old.rds", destinationPath = dPath, key = "polygonID")
  rows <- CacheGeoRead(led, toyArea(2, 8), verbose = 0)
  expect_identical(rows$polygonID, "P1")
  expect_identical(sf::st_crs(rows), sf::st_crs(toyCRS))
})

test_that("a second geometry column stays an attribute through writes and reads", {
  testInit(c("sf", "terra"))
  dPath <- checkPath(tempdir2(), create = TRUE)
  rows <- toyRows()
  rows$core <- sf::st_buffer(sf::st_centroid(sf::st_geometry(rows)), 1000) # a 1 km core in each square
  led <- newToyLedger(dPath, rows)
  expect_s3_class(readRDS(file.path(dPath, "toy.rds")), "sf")
  CacheGeoWrite(led, toySquare("P4", 50, 60), verbose = 0)
  back <- CacheGeoRead(led, area = NULL, verbose = 0)
  expect_identical(attr(back, "sf_column"), "geometry")
  expect_true("core" %in% names(back))
  expect_equal(as.numeric(sf::st_area(back)), rep(1e8, 4)) # the 10 x 10 km squares, not the cores
  ## an area that misses P1's core but not P1
  expect_identical(CacheGeoRead(led, toyArea(0.5, 2), verbose = 0)$polygonID, "P1")

  ## a ledger saved as a data.frame, as before: its sf_column attribute names the geometry
  old <- as.data.frame(rows)
  old <- old[, c("polygonID", "core", "geometry")] # core first: st_as_sf() alone would take it
  saveRDS(old, file.path(dPath, "old.rds"))
  oldLed <- CacheGeoLedger("old.rds", destinationPath = dPath, key = "polygonID")
  expect_identical(attr(CacheGeoRead(oldLed, area = NULL, verbose = 0), "sf_column"), "geometry")
})

test_that("CacheGeoRead has no side effects on a shared-disk remote", {
  testInit(c("sf", "terra"))
  dPath <- checkPath(tempdir2(), create = TRUE)
  remote <- file.path(tempdir2(), "ledgers")
  led <- CacheGeoLedger("toy.rds", remote = remote, destinationPath = dPath, key = "polygonID")
  expect_identical(NROW(CacheGeoRead(led, area = NULL, verbose = 0)), 0L)
  expect_false(dir.exists(remote))
  expect_false(file.exists(file.path(dPath, "toy.rds")))

  CacheGeoWrite(led, toyRows(), verbose = 0)
  expect_true(file.exists(file.path(remote, "toy.rds")))
  remoteMd5 <- digest::digest(file = file.path(remote, "toy.rds"))
  filesBefore <- sort(list.files(remote, all.files = TRUE))
  rows <- CacheGeoRead(led, toyArea(2, 8), verbose = 0)
  expect_identical(rows$polygonID, "P1")
  expect_identical(digest::digest(file = file.path(remote, "toy.rds")), remoteMd5)
  expect_identical(sort(list.files(remote, all.files = TRUE)), filesBefore)
})

test_that("a second user reads what the first wrote, and skips the copy when the md5 matches", {
  testInit(c("sf", "terra"))
  remote <- file.path(tempdir2(), "ledgers")
  user1 <- CacheGeoLedger("toy.rds", remote = remote, destinationPath = checkPath(tempdir2(), create = TRUE),
                          key = "polygonID")
  user2 <- CacheGeoLedger("toy.rds", remote = remote, destinationPath = checkPath(tempdir2(), create = TRUE),
                          key = "polygonID")
  CacheGeoWrite(user1, toyRows(), verbose = 0)
  expect_message(CacheGeoRead(user2, toyArea(2, 8), verbose = 1), "downloaded")
  expect_message(CacheGeoRead(user2, toyArea(2, 8), verbose = 1), "up to date")
  CacheGeoWrite(user1, toySquare("P4", 50, 60), verbose = 0)
  expect_identical(NROW(CacheGeoRead(user2, area = NULL, verbose = 0)), 4L)
})

test_that("CacheGeoWrite to a read-only URL stops", {
  testInit(c("sf", "terra"))
  led <- CacheGeoLedger("toy.rds", remote = "https://example.org/ledgers",
                        destinationPath = checkPath(tempdir2(), create = TRUE))
  expect_error(CacheGeoWrite(led, toyRows(), verbose = 0), "read-only")
})

test_that("a local-only ledger used twice works", {
  testInit(c("sf", "terra"))
  dPath <- checkPath(tempdir2(), create = TRUE)
  led <- CacheGeoLedger("local.rds", destinationPath = dPath, key = "polygonID")
  calls <- 0
  compute <- function(area) {
    calls <<- calls + 1
    toySquare("P1", 0, 10)
  }
  first <- CacheGeo(led, toyArea(2, 8), compute, verbose = 0)
  second <- CacheGeo(led, toyArea(2, 8), compute, verbose = 0)
  expect_identical(calls, 1)
  expect_identical(first$polygonID, "P1")
  expect_identical(second$polygonID, "P1")
  ## the old call with purge = 7 (it is ignored: a local-only ledger is never purged)
  expect_no_error(
    CacheGeo(targetFile = "local.rds", domain = toyArea(2, 8), destinationPath = dPath, purge = 7,
             verbose = 0)
  )
})

test_that("CacheGeo computes only when the area is not covered, and compute errors propagate", {
  testInit(c("sf", "terra"))
  led <- newToyLedger(checkPath(tempdir2(), create = TRUE), rows = toySquare("P1", 0, 10))
  calls <- character()
  compute <- function(area) {
    calls <<- c(calls, "run")
    toySquare("P2", 10, 20)
  }
  CacheGeo(led, toyArea(2, 8), compute, verbose = 0)
  expect_length(calls, 0)
  out <- CacheGeo(led, toyArea(5, 15), compute, verbose = 0)
  expect_length(calls, 1)
  expect_identical(sort(out$polygonID), c("P1", "P2"))
  CacheGeo(led, toyArea(5, 15), compute, verbose = 0)
  expect_length(calls, 1)

  boom <- function(area) stop("the fit failed")
  expect_error(CacheGeo(led, toyArea(100, 110), boom, verbose = 0), "the fit failed")
})

## fireSense_ignitionFit keeps xgboost models in a list-column. Read back from an rds, such a column is
## an ALTREP list that data.table::copy() / as.data.table() stop on ("ALTLIST classes must provide a
## Set_elt method"), so ledger rows must never go through them.
test_that("a list-column holding an xgboost model survives write, read, upsert and a second writer", {
  skip_if_not_installed("xgboost")
  testInit(c("sf", "terra"))
  local_cacheGeoReads()
  x <- cbind(a = c(0, 1, 2, 3, 4, 5), b = c(1, 0, 1, 0, 1, 0))
  model <- xgboost::xgb.train(params = list(objective = "binary:logistic"),
                              data = xgboost::xgb.DMatrix(x, label = c(0, 1, 0, 1, 0, 1)), nrounds = 2)
  withModel <- function(id, x0, x1) {
    row <- toySquare(id, x0, x1)
    row$fit <- I(list(list(model)))
    row
  }
  remote <- file.path(tempdir2(), "ledgers")
  led <- CacheGeoLedger("boost.rds", remote = remote, destinationPath = checkPath(tempdir2(), create = TRUE),
                        key = "polygonID")
  CacheGeoWrite(led, withModel("A", 0, 10), verbose = 0)
  CacheGeoWrite(led, withModel("B", 10, 20), verbose = 0) # A is read back from the rds here
  CacheGeoWrite(led, withModel("A", 0, 10), verbose = 0)  # an upsert
  other <- CacheGeoLedger("boost.rds", remote = remote, destinationPath = checkPath(tempdir2(), create = TRUE),
                          key = "polygonID")
  rows <- CacheGeoRead(other, area = NULL, verbose = 0)
  expect_identical(rows$polygonID, c("A", "B"))
  expect_length(predict(rows$fit[[2]][[1]], x), 6L)
})

## The xgboost tests here and in test-cacheGeo-localFile.R take their ledgers back out of the
## session cache: see local_cacheGeoReads().
test_that("no xgboost model is left in the CacheGeo session cache", {
  hasBooster <- function(x) inherits(x, "xgb.Booster") ||
    (is.list(x) && any(vapply(x, hasBooster, logical(1))))
  expect_false(hasBooster(unname(eapply(.cacheGeoSession$reads, `[[`, "rows"))))
})

test_that("two processes upserting different keys into one shared-disk ledger both survive", {
  skip_on_os("windows")
  skip_on_cran()
  skip_if_not_installed("sf")
  cp <- checkPath(tempfile("concurrent"), create = TRUE)
  remote <- file.path(cp, "ledgers")
  rowsFile <- file.path(cp, "rows.rds")
  nProc <- 2L
  nEach <- 4L
  script <- file.path(cp, "writer.R")
  go <- file.path(cp, "go")
  writeLines(c(
    childProcessPreamble(),
    'p <- commandArgs(trailingOnly = TRUE)[1]',
    sprintf('led <- CacheGeoLedger("toy.rds", remote = "%s", destinationPath = file.path("%s", paste0("local", p)), key = "polygonID")',
            remote, cp),
    sprintf('file.create(paste0("%s", p))', file.path(cp, "ready")),
    sprintf('while (!file.exists("%s")) Sys.sleep(0.05)', go),
    sprintf('for (i in seq_len(%d)) {', nEach),
    '  x0 <- (as.integer(p) * 100 + i) * 20',
    '  box <- sf::st_polygon(list(rbind(c(x0, 0), c(x0 + 10, 0), c(x0 + 10, 10), c(x0, 10), c(x0, 0))))',
    '  row <- sf::st_sf(polygonID = paste0("w", p, "_", i), geometry = sf::st_sfc(box, crs = 32618))',
    '  CacheGeoWrite(led, row, verbose = 0)',
    '}',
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
  final <- readRDS(file.path(remote, "toy.rds"))
  expect_identical(NROW(final), nProc * nEach)
  expect_identical(anyDuplicated(final$polygonID), 0L)
})

## Two writers on one machine, for the remotes that had no lock: a Google Drive folder (faked by a
## folder, with the Drive calls mocked) and no remote (one local file). Each write is slowed so the
## second writer reads the ledger before the first has written it back; without a lock across
## processes the later write drops the earlier writer's row (the lost update of 2026-10-08).
for (remoteType in c("drive", "none")) {
  test_that(paste0("two processes writing one ledger both keep their rows (remote: ", remoteType, ")"), {
    skip_on_os("windows")
    skip_on_cran()
    skip_if_not_installed("sf")
    skip_if_not_installed("googledrive")
    cp <- checkPath(tempfile("concurrent"), create = TRUE)
    fakeDrive <- checkPath(file.path(cp, "fakeDrive"), create = TRUE)
    nProc <- 2L
    nEach <- 2L
    script <- file.path(cp, "writer.R")
    go <- file.path(cp, "go")
    dPath <- if (identical(remoteType, "none")) 'file.path(cp, "local")' else 'file.path(cp, paste0("local", p))'
    writeLines(c(
      childProcessPreamble(),
      'p <- as.integer(commandArgs(trailingOnly = TRUE)[1])',
      sprintf('cp <- "%s"; fakeDrive <- "%s"', cp, fakeDrive),
      'mock <- function(name, value) utils::assignInNamespace(name, value, "reproducible")',
      '## Drive, as a folder: the state is the file and its md5; a push copies; a fetch copies back',
      'mock(".gdrivePrepareAuth", function(...) "token")',
      'mock(".gdriveRestoreAuth", function(...) invisible(NULL))',
      'mock(".geoRemoteState", function(ledger) {',
      '  f <- file.path(fakeDrive, ledger$file)',
      '  if (identical(ledger$remoteType, "drive") && file.exists(f))',
      '    list(exists = TRUE, md5 = digest::digest(file = f), url = f, id = f) else list(exists = FALSE, md5 = NULL, url = NULL)',
      '})',
      'mock(".geoPush", function(ledger) {',
      '  reproducible:::.copyViaTemp(ledger$path, file.path(fakeDrive, ledger$file)); invisible(NULL)',
      '})',
      'mock(".geoDriveDownload", function(id, path, ...) reproducible:::.copyViaTemp(id, path))',
      '## the slow step: the merge takes 1 s, so the writers overlap',
      'merge <- reproducible:::.geoMerge',
      'mock(".geoMerge", function(...) { Sys.sleep(1); merge(...) })',
      sprintf('remote <- if ("%s" == "drive") "fakeFolderId" else NULL', remoteType),
      sprintf('led <- CacheGeoLedger("toy.rds", remote = remote, remoteType = "%s", destinationPath = %s, key = "polygonID")',
              if (identical(remoteType, "drive")) "drive" else "auto", dPath),
      sprintf('file.create(paste0("%s", p))', file.path(cp, "ready")),
      sprintf('while (!file.exists("%s")) Sys.sleep(0.05)', go),
      'Sys.sleep((p - 1) * 0.5)',
      sprintf('for (i in seq_len(%d)) {', nEach),
      '  x0 <- (p * 100 + i) * 20',
      '  box <- sf::st_polygon(list(rbind(c(x0, 0), c(x0 + 10, 0), c(x0 + 10, 10), c(x0, 10), c(x0, 0))))',
      '  row <- sf::st_sf(polygonID = paste0("w", p, "_", i), geometry = sf::st_sfc(box, crs = 32618))',
      '  CacheGeoWrite(led, row, verbose = 0)',
      '}',
      'cat("WRITER DONE\\n")'
    ), script)
    logs <- file.path(cp, paste0("writer", seq_len(nProc), ".log"))
    Rscript <- file.path(R.home("bin"), "Rscript")
    withr::with_envvar(c(R_USER_CACHE_DIR = file.path(cp, "userCache")),
      Map(function(p, lg) system2(Rscript, c(shQuote(script), p), stdout = lg, stderr = lg, wait = FALSE),
          seq_len(nProc), logs))
    finished <- function() vapply(logs, function(lg) file.exists(lg) &&
                                    any(grepl("^WRITER DONE|^Error", readLines(lg, warn = FALSE))), logical(1))
    deadline <- Sys.time() + 300
    while (sum(file.exists(paste0(file.path(cp, "ready"), seq_len(nProc)))) < nProc &&
           !all(finished()) && Sys.time() < deadline) Sys.sleep(0.1)
    file.create(go)
    deadline <- Sys.time() + 300
    while (!all(finished()) && Sys.time() < deadline) Sys.sleep(0.5)
    expect_true(all(vapply(logs, function(lg) "WRITER DONE" %in% readLines(lg, warn = FALSE), logical(1))))
    final <- readRDS(if (identical(remoteType, "drive")) file.path(fakeDrive, "toy.rds") else
      file.path(cp, "local", "toy.rds"))
    expect_setequal(final$polygonID, paste0("w", rep(seq_len(nProc), each = nEach), "_", seq_len(nEach)))
  })
}

## Each write must start from the ledger as it is on Drive. Fetched through prepInputs(), a
## writer whose destinationPath (or the destinationPathShared stash) already held an older copy
## kept it, and its write dropped the rows written since, with no other process running.
test_that("Drive remote: writers in turn, each with its own destinationPath, keep every row", {
  skip_on_cran()
  testInit(c("sf", "terra"), needGoogleDriveAuth = TRUE)
  folder <- googledrive::drive_mkdir(paste0("cacheGeoFamily_", rndstr(1, 6)))
  on.exit(try(googledrive::drive_rm(folder), silent = TRUE), add = TRUE)
  shared <- checkPath(tempdir2(), create = TRUE)
  withr::local_options(reproducible.destinationPathShared = shared)
  dPaths <- list(A = tempdir2(), B = tempdir2())
  writer <- function(who) CacheGeoLedger("toy.rds", remote = googledrive::as_id(folder$id),
                                         destinationPath = dPaths[[who]], key = "polygonID")
  CacheGeoWrite(writer("A"), toySquare("a1", 0, 10), verbose = 0)
  CacheGeoWrite(writer("B"), toySquare("b1", 20, 30), verbose = 0)
  CacheGeoWrite(writer("A"), toySquare("a2", 40, 50), verbose = 0)
  final <- CacheGeoWrite(writer("B"), toySquare("b2", 60, 70), verbose = 0)
  expect_setequal(final$polygonID, c("a1", "b1", "a2", "b2"))
  reader <- CacheGeoLedger("toy.rds", remote = googledrive::as_id(folder$id),
                           destinationPath = checkPath(tempdir2(), create = TRUE), key = "polygonID")
  expect_setequal(CacheGeoRead(reader, area = NULL, verbose = 0)$polygonID, c("a1", "b1", "a2", "b2"))
})

## Google Drive: needs a token, as the other Drive tests do. The folder is created for the test.
test_that("Drive remote: write, public-style read, no upload on read, no folder creation on read", {
  skip_on_cran()
  testInit(c("sf", "terra"), needGoogleDriveAuth = TRUE)
  folderName <- paste0("cacheGeoFamily_", rndstr(1, 6))
  folder <- googledrive::drive_mkdir(folderName)
  on.exit(try(googledrive::drive_rm(folder), silent = TRUE), add = TRUE)
  remote <- googledrive::as_id(folder$id)

  led <- CacheGeoLedger("toy.rds", remote = remote, destinationPath = checkPath(tempdir2(), create = TRUE),
                        key = "polygonID")
  CacheGeoWrite(led, toyRows(), verbose = 0)
  inFolder <- googledrive::drive_ls(remote)
  expect_identical(inFolder$name, "toy.rds")
  md5 <- inFolder$drive_resource[[1]]$md5Checksum

  ## a reader with its own empty destinationPath
  reader <- CacheGeoLedger("toy.rds", remote = remote, destinationPath = checkPath(tempdir2(), create = TRUE),
                           key = "polygonID")
  expect_identical(CacheGeoRead(reader, toyArea(2, 8), verbose = 0)$polygonID, "P1")
  expect_message(CacheGeoRead(reader, toyArea(2, 8), verbose = 1), "up to date")

  ## writing the same content again does not upload
  CacheGeoWrite(led, toySquare("P1", 0, 10), verbose = 0)
  expect_identical(googledrive::drive_ls(remote)$drive_resource[[1]]$md5Checksum, md5)
  expect_identical(NROW(googledrive::drive_ls(remote)), 1L)

  ## a read of a folder name that does not exist creates nothing
  ## A server-side name query: drive_find(pattern =) would list the whole Drive and filter locally
  missingQuery <- sprintf("name = '%s_missing'", folderName)
  before <- NROW(googledrive::drive_find(q = missingQuery))
  ghost <- CacheGeoLedger("toy.rds", remote = paste0(folderName, "_missing"), remoteType = "drive",
                          destinationPath = checkPath(tempdir2(), create = TRUE))
  suppressWarnings(CacheGeoRead(ghost, area = NULL, verbose = 0))
  expect_identical(NROW(googledrive::drive_find(q = missingQuery)), before)
})

test_that(".geoRemoteState() asks Drive only for the ledger's file name", {
  skip_if_not_installed("googledrive")
  seen <- new.env()
  res <- function(id, time) list(id = id, modifiedTime = time, md5Checksum = paste0("md5", id),
                                 webViewLink = paste0("url", id))
  listing <- NULL
  fakeLs <- function(path, pattern = NULL, q = NULL, ...) {
    seen$q <- q
    listing
  }
  mk <- function(...) {
    x <- list(...)
    d <- data.frame(name = vapply(x, `[[`, "", "name"), id = vapply(x, function(i) i$res$id, ""))
    d$drive_resource <- lapply(x, `[[`, "res")
    d
  }
  local_mocked_bindings(.geoDriveFolder = function(ledger, create) googledrive::as_dribble(),
                        .package = "reproducible")
  local_mocked_bindings(drive_ls = fakeLs, .package = "googledrive")
  ledger <- list(remoteType = "drive", remote = "folder", file = "my ledger's.rds")

  listing <- mk(list(name = "my ledger's.rds", res = res("old", "2024-01-01T00:00:00Z")),
                list(name = "my ledger's.rds", res = res("new", "2025-01-01T00:00:00Z")))
  st <- reproducible:::.geoRemoteState(ledger)
  expect_identical(seen$q, "name = 'my ledger\\'s.rds'")
  expect_true(st$exists)
  expect_identical(st$id, "new")
  expect_identical(st$md5, "md5new")
  expect_identical(st$url, "urlnew")

  listing <- mk(list(name = "other.rds", res = res("x", "2024-01-01T00:00:00Z")))
  expect_false(reproducible:::.geoRemoteState(ledger)$exists)

  listing <- mk(list(name = "my ledger's.rds", res = res("only", "2024-01-01T00:00:00Z")))
  expect_identical(reproducible:::.geoRemoteState(ledger)$id, "only")
})

test_that(".cloudNameEqualsQuery() escapes quotes and backslashes", {
  expect_identical(reproducible:::.cloudNameEqualsQuery("a.b"), "name = 'a.b'")
  expect_identical(reproducible:::.cloudNameEqualsQuery("a\\b'c"), "name = 'a\\\\b\\'c'")
})
