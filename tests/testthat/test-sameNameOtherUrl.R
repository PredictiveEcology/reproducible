# #725: two urls whose files share a name, into ONE destinationPath (no destinationPathShared).
# CHECKSUMS.txt lists a file by name, so the second url was handed the first url's file with no
# GET. The `.hash` sidecar beside a file records the url it came from. A file:// url writes no
# sidecar, so the namesake test uses a local HTTP server (startTestHttpServer(), helper-httpServer.R).

nGets <- function(srv) {
  if (!file.exists(srv$requests)) return(0L)
  sum(startsWith(readLines(srv$requests, warn = FALSE), "GET"))
}

test_that("N1: a namesake from another url replaces the file in one destinationPath (#725)", {
  ## the sidecar that records a file's url is written by the httr2/curl download only
  skip_if_not_installed("httr2")
  skip_if_not_installed("curl")
  testInit("digest")
  bodyA <- charToRaw("release A\n")
  bodyB <- charToRaw(strrep("release B\n", 20))
  etagOf <- function(b) { f <- tempfile(); writeBin(b, f); paste0('"', unname(tools::md5sum(f)), '"') }
  sA <- startTestHttpServer(bodyA, name = "data.csv", etag = etagOf(bodyA))
  sB <- startTestHttpServer(bodyB, name = "data.csv", etag = etagOf(bodyB))
  on.exit({sA$stop(); sB$stop()}, add = TRUE)
  d <- file.path(tmpdir, "proj")
  pp <- function(url) {
    msgs <- character()
    p <- withCallingHandlers(
      preProcess(url = url, targetFile = "data.csv", archive = NA, fun = NA,
                 destinationPath = d, verbose = 1)$targetFilePath,
      message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
    list(path = p, msg = paste(msgs, collapse = "\n"))
  }
  content <- function(r) readBin(r$path, "raw", file.size(r$path))

  rA <- pp(sA$url)
  expect_identical(content(rA), bodyA)
  expect_false(grepl("Two urls share", rA$msg))

  rB <- pp(sB$url)
  expect_identical(content(rB), bodyB)
  expect_gte(nGets(sB), 1L)
  expect_match(rB$msg, "Two urls share the file name data.csv")
  ## B's file is the clean state for B: one sidecar, and the next call downloads nothing
  expect_length(list.files(d, pattern = "^\\.data\\.csv_.*\\.hash$", all.files = TRUE), 1L)
  getsB <- nGets(sB)
  rB2 <- pp(sB$url)
  expect_identical(nGets(sB), getsB)
  expect_false(grepl("Two urls share", rB2$msg))

  ## and back: A downloads again, which is expected
  getsA <- nGets(sA)
  rA2 <- pp(sA$url)
  expect_identical(content(rA2), bodyA)
  expect_gt(nGets(sA), getsA)
  expect_match(rA2$msg, "Two urls share the file name data.csv")
})

test_that("N3: if the second url cannot be downloaded, the first url's file is still there (#725)", {
  ## the sidecar that records a file's url is written by the httr2/curl download only
  skip_if_not_installed("httr2")
  skip_if_not_installed("curl")
  testInit("digest")
  bodyA <- charToRaw("release A\n")
  sA <- startTestHttpServer(bodyA, name = "data.csv", etag = '"a"')
  sB <- startTestHttpServer(charToRaw("release B\n"), name = "other.csv", etag = '"b"')
  on.exit({sA$stop(); sB$stop()}, add = TRUE)
  d <- file.path(tmpdir, "proj")
  pp <- function(url) preProcess(url = url, targetFile = "data.csv", archive = NA, fun = NA,
                                 destinationPath = d, verbose = -1)$targetFilePath
  p <- pp(sA$url)
  urlB404 <- sub("other.csv", "data.csv", sB$url) # B's server has no data.csv
  expect_error(suppressWarnings(pp(urlB404)))
  expect_identical(readBin(p, "raw", file.size(p)), bodyA)
})

test_that("N4: a namesake archive does not leave the first archive's extracted file in use (#725)", {
  ## the sidecar that records a file's url is written by the httr2/curl download only
  skip_if_not_installed("httr2")
  skip_if_not_installed("curl")
  testInit("digest")
  skip_if(!nzchar(Sys.which("zip")), "zip binary not available")
  mkzip <- function(txt) {
    z <- tempfile(); dir.create(z)
    writeLines(txt, file.path(z, "a.txt"))
    withr::with_dir(z, utils::zip("data.zip", "a.txt", flags = "-q"))
    readBin(file.path(z, "data.zip"), "raw", file.size(file.path(z, "data.zip")))
  }
  etagOf <- function(b) { f <- tempfile(); writeBin(b, f); paste0('"', unname(tools::md5sum(f)), '"') }
  zA <- mkzip("zip A"); zB <- mkzip(strrep("zip B ", 50))
  sA <- startTestHttpServer(zA, name = "data.zip", etag = etagOf(zA))
  sB <- startTestHttpServer(zB, name = "data.zip", etag = etagOf(zB))
  on.exit({sA$stop(); sB$stop()}, add = TRUE)
  d <- file.path(tmpdir, "proj")
  pp <- function(url) capture.output(type = "output", suppressMessages(
    preProcess(url = url, targetFile = "a.txt", fun = NA, destinationPath = d, verbose = -1)))
  pp(sA$url)
  expect_identical(readLines(file.path(d, "a.txt")), "zip A")
  pp(sB$url)
  expect_identical(readLines(file.path(d, "a.txt")), strrep("zip B ", 50))
})

test_that("N2: a file with no sidecar is used as before (#725)", {
  testInit("digest")
  src <- file.path(tmpdir, "src"); dir.create(src)
  writeLines("mine", file.path(src, "data.csv"))
  d <- file.path(tmpdir, "proj"); dir.create(d)
  file.copy(file.path(src, "data.csv"), d)
  expect_length(list.files(d, pattern = "\\.hash$", all.files = TRUE), 0L)
  msgs <- character()
  withCallingHandlers(
    preProcess(url = paste0("file://", normPath(file.path(src, "data.csv"))), targetFile = "data.csv",
               archive = NA, fun = NA, destinationPath = d, verbose = 1),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_false(any(grepl("Two urls share", msgs)))
  expect_identical(readLines(file.path(d, "data.csv")), "mine")
})

## reproducible.acceptUrlChange: a host moved its files; the local copy is kept, not downloaded again.
## The new url is one that cannot be fetched, so any attempt to download it errors.
test_that("N5: acceptUrlChange keeps a local file whose sidecar names another url", {
  testInit("digest")
  d <- file.path(tmpdir, "proj"); dir.create(d)
  f <- file.path(d, "data.csv")
  writeLines("release A", f)
  oldUrl <- "https://old.example.invalid/pub/data.csv"
  newUrl <- "https://new.example.invalid/pub/data.csv"
  setup <- function() {
    writeLines("release A", f)
    unlink(list.files(d, pattern = "\\.hash$", all.files = TRUE, full.names = TRUE))
    Checksums(path = d, write = TRUE, files = "data.csv", verbose = -1)
    makeRemoteHashFile(oldUrl, d, "data.csv", "oldremotehash", algorithm = "md5", etag = '"oldetag"',
                       write = TRUE)
  }
  sidecars <- function() list.files(d, pattern = "^\\.data\\.csv_.*\\.hash$", all.files = TRUE,
                                    full.names = TRUE)
  pp <- function()
    preProcess(url = newUrl, targetFile = "data.csv", archive = NA, fun = NA,
               destinationPath = d, verbose = 1)

  ## option TRUE: accepted, no download, sidecar now names the new url
  setup()
  withr::local_options(reproducible.acceptUrlChange = TRUE)
  msgs <- character()
  withCallingHandlers(pp(), message = function(m) {
    msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_true(any(grepl(oldUrl, msgs, fixed = TRUE) & grepl(newUrl, msgs, fixed = TRUE) &
                    grepl("without downloading", msgs)))
  expect_identical(readLines(f), "release A")
  expect_identical(normPath(sidecars()), normPath(.remoteHashFilePath(newUrl, d, "data.csv")))
  parsed <- .parseRemoteHashFile(sidecars())
  expect_identical(parsed$url, newUrl)
  expect_null(parsed$etag)
  expect_false(identical(parsed$hash, "oldremotehash"))

  ## option TRUE but the file no longer passes its checksums: as before, it is fetched (and fails here)
  setup()
  writeLines("tampered", f)
  expect_error(suppressWarnings(pp()))

  ## option TRUE but no CHECKSUMS.txt row for the file: nothing to verify against, so it is fetched
  setup()
  unlink(identifyCHECKSUMStxtFile(d))
  expect_error(suppressWarnings(pp()))

  ## option FALSE (default): as before, the file is fetched (and fails here)
  setup()
  options(reproducible.acceptUrlChange = FALSE)
  expect_error(suppressWarnings(pp()))
  expect_identical(readLines(f), "release A") # old file is kept when the new url fails (N3)
})
