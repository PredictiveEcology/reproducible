## A server answers one request with 408 Request Timeout, then well: the download is retried.
test_that("dlGeneric retries a 408 (request timeout)", {
  skip_if_not_installed("httr2")
  testInit()
  srv <- startTestHttpServer(as.raw(1:200), expiredFirst = 1L, transientStatus = 408L)
  on.exit(srv$stop(), add = TRUE)
  res <- suppressMessages(dlGeneric(srv$url, tempdir2(rndstr(1, 6))))
  expect_identical(readBin(res$destFile, "raw", 300L), as.raw(1:200))
})

## The server's ETag is the md5 of the file, so the bytes can be checked as they arrive.
test_that("prepInputs checks a download against the md5 the server gives for it", {
  skip_if_not_installed("httr2")
  testInit()
  body <- charToRaw("hello world, a file of some bytes\n")
  md5 <- digest::digest(body, algo = "md5", serialize = FALSE)
  serve <- function(...)
    startTestHttpServer(body, name = "hash.txt", etag = paste0('"', md5, '"'), ...)
  getIt <- function(srv) {
    td <- tempdir2(rndstr(1, 6))
    list(td = td, out = prepInputs(url = srv$url, destinationPath = td, fun = NA, verbose = 1))
  }

  # one damaged download: fetched again, and the good file is recorded
  srv <- serve(corruptFirst = 1L)
  on.exit(srv$stop(), add = TRUE)
  r <- suppressMessages(getIt(srv))
  expect_identical(readBin(file.path(r$td, "hash.txt"), "raw", 100L), body)
  expect_identical(sum(grepl("^GET", readLines(srv$requests))), 2L)
  sidecar <- makeRemoteHashFile(srv$url, r$td, "hash.txt", "")
  expect_identical(.parseRemoteHashFile(sidecar)$hash, md5)

  # two damaged downloads: stops, naming the url and both hashes, and nothing vouches for the file
  srv2 <- serve(corruptFirst = 99L)
  on.exit(srv2$stop(), add = TRUE)
  td <- tempdir2(rndstr(1, 6))
  err <- expect_error(
    suppressMessages(prepInputs(url = srv2$url, destinationPath = td, fun = NA, verbose = 1)),
    "does not match the md5")
  expect_match(conditionMessage(err), srv2$url, fixed = TRUE)
  expect_match(conditionMessage(err), md5, fixed = TRUE)
  expect_false(file.exists(file.path(td, "hash.txt")))
  expect_false(any(grepl("hash.txt", readLines(file.path(td, "CHECKSUMS.txt")), fixed = TRUE)))
  expect_false(file.exists(makeRemoteHashFile(srv2$url, td, "hash.txt", "")))
})

md5Etag <- function(b) paste0('"', digest::digest(b, algo = "md5", serialize = FALSE), '"')

test_that("a local file CHECKSUMS.txt vouches for is kept when the remote has changed", {
  skip_if_not_installed("httr2")
  testInit()
  b1 <- charToRaw("version one of the file....\n")
  b2 <- charToRaw("version TWO of the file....\n")
  td <- tempdir2(rndstr(1, 6))
  s1 <- startTestHttpServer(b1, name = "hash.txt", etag = md5Etag(b1))
  on.exit(s1$stop(), add = TRUE)
  suppressMessages(prepInputs(url = s1$url, destinationPath = td, fun = NA, verbose = 1))
  unlink(list.files(td, pattern = "hash$", full.names = TRUE, all.files = TRUE)) # no sidecar
  s2 <- startTestHttpServer(b2, name = "hash.txt", etag = md5Etag(b2))
  on.exit(s2$stop(), add = TRUE)
  expect_no_error(suppressMessages(
    prepInputs(url = s2$url, destinationPath = td, fun = NA, verbose = 1)))
  expect_identical(readBin(file.path(td, "hash.txt"), "raw", 100L), b1)
})

test_that("a dlFun's file is not compared with the md5 of the bytes at the url", {
  skip_if_not_installed("httr2")
  testInit()
  b <- charToRaw("raw remote bytes\n")
  td <- tempdir2(rndstr(1, 6))
  srv <- startTestHttpServer(b, name = "raw.txt", etag = md5Etag(b))
  on.exit(srv$stop(), add = TRUE)
  assign("myDl", function(url, destinationPath) {
    writeLines(toupper(readLines(url)), file.path(destinationPath, "processed.txt"))
    "done"
  }, envir = globalenv())
  on.exit(rm("myDl", envir = globalenv()), add = TRUE)
  expect_no_error(suppressMessages(prepInputs(
    url = srv$url, targetFile = "processed.txt", destinationPath = td, fun = NA, verbose = 1,
    dlFun = quote(myDl(url = url, destinationPath = destinationPath)))))
  expect_true(file.exists(file.path(td, "processed.txt")))
})

test_that("a gzip-encoded body is not checked against the ETag (md5 of the stored bytes)", {
  skip_if_not_installed("httr2")
  testInit()
  b <- charToRaw("some bytes of text, some bytes of text, some bytes of text\n")
  gz <- tempfile(fileext = ".gz")
  con <- gzfile(gz, "wb"); writeBin(b, con); close(con)
  stored <- readBin(gz, "raw", file.size(gz))
  td <- tempdir2(rndstr(1, 6))
  srv <- startTestHttpServer(stored, name = "enc.txt", etag = md5Etag(stored),
                             extraHeaders = "Content-Encoding: gzip")
  on.exit(srv$stop(), add = TRUE)
  expect_no_error(suppressMessages(
    prepInputs(url = srv$url, destinationPath = td, fun = NA, verbose = 1)))
  expect_identical(readBin(file.path(td, "enc.txt"), "raw", 100L), b)
  expect_identical(sum(grepl("^GET", readLines(srv$requests))), 1L)
})
