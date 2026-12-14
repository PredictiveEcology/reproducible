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
  serve <- function(...) startTestHttpServer(body, name = "hash.txt", etag = paste0('"', md5, '"'),
                                             dir = tempfile("httpServer"), ...)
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
  expect_identical(.parseRemoteHashFile(makeRemoteHashFile(srv$url, r$td, "hash.txt", ""))$hash, md5)

  # two damaged downloads: stops, naming the url and both hashes, and nothing vouches for the file
  srv2 <- serve(corruptFirst = 2L)
  on.exit(srv2$stop(), add = TRUE)
  td <- tempdir2(rndstr(1, 6))
  err <- expect_error(suppressMessages(prepInputs(url = srv2$url, destinationPath = td, fun = NA, verbose = 1)),
                      "does not match the md5")
  expect_match(conditionMessage(err), srv2$url, fixed = TRUE)
  expect_match(conditionMessage(err), md5, fixed = TRUE)
  expect_false(file.exists(file.path(td, "hash.txt")))
  expect_false(any(grepl("hash.txt", readLines(file.path(td, "CHECKSUMS.txt")), fixed = TRUE)))
  expect_false(file.exists(makeRemoteHashFile(srv2$url, td, "hash.txt", "")))
})
