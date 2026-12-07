## Some servers end every connection after a fixed number of bytes (one cut each large download at
## about 1.08 GB, with curl error 18 over HTTP/1.1 and 92 over HTTP/2), so the file never arrives
## in one transfer however often it is retried. When the server takes Range requests,
## dlGeneric() now fetches the rest and appends it.

reqLog <- function(srv) {
  if (file.exists(srv$requests)) trimws(readLines(srv$requests, warn = FALSE)) else character()
}

test_that("a download cut short is completed with Range requests", {
  skip_on_cran()
  skip_if_not_installed("httr2")
  skip_if_not_installed("curl")
  testInit()

  body <- as.raw(sample(0:255, 3e6, TRUE))
  dp <- checkPath(file.path(tmpdir, "dl"), create = TRUE)
  ## plain httr2 (verbose = 0) and streamed (verbose = 1) paths both
  for (v in c(0, 1)) {
    srv <- startTestHttpServer(body, cutAt = 1e6, ranges = "honour")
    unlink(dir(dp, full.names = TRUE, all.files = TRUE, no.. = TRUE))
    res <- dlGeneric(srv$url, destinationPath = dp, verbose = v)
    expect_identical(readBin(res$destFile, "raw", length(body) + 1), body)
    expect_identical(dir(dp, all.files = TRUE, no.. = TRUE), "file.bin")
    gets <- grep("^GET", reqLog(srv), value = TRUE)
    if (v == 0) {
      expect_identical(gets, c("GET /file.bin",
                               "GET /file.bin Range: bytes=1000000-",
                               "GET /file.bin Range: bytes=2000000-"))
    } else {
      ## the streamed path may lose what curl had buffered when the connection closed, so a
      ## range can start a little earlier; it is still one request at a time from the end
      expect_identical(gets[1], "GET /file.bin")
      expect_true(all(grepl("^GET /file.bin Range: bytes=[0-9]+-$", gets[-1])), info = toString(gets))
      expect_gte(length(gets), 3L)
    }
    srv$stop()
  }
})

test_that("a cut-short download is not resumed when the server ignores Range, or with resumeTries = 0", {
  skip_on_cran()
  skip_if_not_installed("httr2")
  skip_if_not_installed("curl")
  testInit()

  body <- as.raw(sample(0:255, 3e6, TRUE))
  dp <- checkPath(file.path(tmpdir, "dl"), create = TRUE)

  ## advertises Accept-Ranges but answers 200 with the whole file: nothing is appended
  srv <- startTestHttpServer(body, cutAt = 1e6, ranges = "ignore")
  on.exit(srv$stop(), add = TRUE)
  expect_error(dlGeneric(srv$url, destinationPath = dp, verbose = 0))
  expect_length(dir(dp, all.files = TRUE, no.. = TRUE), 0L)
  expect_identical(grep("^GET", reqLog(srv), value = TRUE),
                   c("GET /file.bin", "GET /file.bin Range: bytes=1000000-"))

  ## resuming switched off
  srv2 <- startTestHttpServer(body, cutAt = 1e6, ranges = "honour")
  on.exit(srv2$stop(), add = TRUE)
  withr::local_options(reproducible.download.resumeTries = 0L)
  expect_error(dlGeneric(srv2$url, destinationPath = dp, verbose = 0))
  expect_length(dir(dp, all.files = TRUE, no.. = TRUE), 0L)
  expect_identical(reqLog(srv2), "GET /file.bin")

  ## too few tries to reach the end: an error, not a short file
  srv3 <- startTestHttpServer(body, cutAt = 1e6, ranges = "honour")
  on.exit(srv3$stop(), add = TRUE)
  withr::local_options(reproducible.download.resumeTries = 1L)
  expect_error(dlGeneric(srv3$url, destinationPath = dp, verbose = 0))
  expect_length(dir(dp, all.files = TRUE, no.. = TRUE), 0L)
})

test_that("a complete download makes one request, as before", {
  skip_on_cran()
  skip_if_not_installed("httr2")
  skip_if_not_installed("curl")
  testInit()

  body <- as.raw(sample(0:255, 3e6, TRUE))
  dp <- checkPath(file.path(tmpdir, "dl"), create = TRUE)
  for (v in c(0, 1)) {
    srv <- startTestHttpServer(body, ranges = "honour")
    unlink(dir(dp, full.names = TRUE, all.files = TRUE, no.. = TRUE))
    res <- dlGeneric(srv$url, destinationPath = dp, verbose = v)
    expect_identical(readBin(res$destFile, "raw", length(body) + 1), body)
    expect_identical(dir(dp, all.files = TRUE, no.. = TRUE), "file.bin")
    ## no HEAD probe, no Range request
    expect_identical(reqLog(srv), "GET /file.bin")
    srv$stop()
  }
})
