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

test_that("an ETag that is hex but not a content hash does not stop the download", {
  skip_if_not_installed("httr2")
  testInit()
  b <- charToRaw("a config file, as GitLab or Hugging Face serve it\n")
  td <- tempdir2(rndstr(1, 6))
  ## a git blob sha1, as Gitea and Hugging Face give: 40 hex, not the sha1 of the body
  srv <- startTestHttpServer(b, name = "cfg.json",
                             etag = paste0('"', strrep("ab", 20), '"'))
  on.exit(srv$stop(), add = TRUE)
  expect_no_error(suppressMessages(
    prepInputs(url = srv$url, destinationPath = td, fun = NA, verbose = 1)))
  expect_identical(readBin(file.path(td, "cfg.json"), "raw", 100L), b)
})

test_that("the hash comes from the GET: no extra HEAD, no saved answer, two GETs for a bad one", {
  skip_if_not_installed("httr2")
  testInit()
  b <- charToRaw("hello world, a file of some bytes\n")
  td <- tempdir2(rndstr(1, 6))
  srv <- startTestHttpServer(b, name = "n.txt", etag = md5Etag(b))
  on.exit(srv$stop(), add = TRUE)
  suppressMessages(prepInputs(url = srv$url, destinationPath = td, fun = NA, verbose = 1))
  l <- readLines(srv$requests)
  expect_identical(c(sum(grepl("^HEAD", l)), sum(grepl("^GET", l))), c(1L, 1L))

  # the saved answer of an earlier HEAD is not what the new bytes are checked against
  td2 <- tempdir2(rndstr(1, 6))
  testthat::with_mocked_bindings(
    .httpHeadMetadata = function(url) stop("Timeout was reached"),
    expect_no_error(suppressMessages(dlGeneric(srv$url, td2, verbose = 1))))
  expect_true(file.exists(file.path(td2, "n.txt")))

  srv2 <- startTestHttpServer(b, name = "bad.txt", etag = md5Etag(b), corruptFirst = 99L)
  on.exit(srv2$stop(), add = TRUE)
  expect_error(suppressMessages(
    prepInputs(url = srv2$url, destinationPath = tempdir2(rndstr(1, 6)), fun = NA, verbose = 1)),
    "does not match the md5")
  expect_identical(sum(grepl("^GET", readLines(srv2$requests))), 2L)
})

test_that("a server that sends no ETag is downloaded from, unchecked", {
  skip_if_not_installed("httr2")
  testInit()
  b <- charToRaw("a file from a server with no ETag\n")
  td <- tempdir2(rndstr(1, 6))
  srv <- startTestHttpServer(b, name = "noetag.txt", etag = NULL)
  on.exit(srv$stop(), add = TRUE)
  expect_no_error(suppressMessages(
    prepInputs(url = srv$url, destinationPath = td, fun = NA, verbose = 1)))
  expect_identical(readBin(file.path(td, "noetag.txt"), "raw", 100L), b)
  expect_identical(.classifyRemoteHashAlgo(NULL), "etag-opaque")
  expect_identical(.classifyRemoteHashAlgo(character()), "etag-opaque")
})

test_that("a failed second download keeps the first; an error in the check is not the download's", {
  skip_if_not_installed("httr2")
  testInit()
  b <- charToRaw("hello world, a file of some bytes\n")
  srv <- startTestHttpServer(b, name = "k.txt", etag = md5Etag(b), corruptFirst = 1L)
  on.exit(srv$stop(), add = TRUE)
  realFetch <- .dlGenericFetch
  n <- 0L
  td <- tempdir2(rndstr(1, 6))
  testthat::with_mocked_bindings(
    .dlGenericFetch = function(...) {
      n <<- n + 1L
      if (n == 2L) stop("connection reset")
      realFetch(...)
    },
    expect_no_error(suppressMessages(dlGeneric(srv$url, td, verbose = 1))))
  expect_true(file.exists(file.path(td, "k.txt")))
  expect_identical(list.files(td, all.files = TRUE, no.. = TRUE), "k.txt")
  # an error inside the check itself is not an error of the download
  td2 <- tempdir2(rndstr(1, 6))
  testthat::with_mocked_bindings(
    .dlDigest = function(...) stop("digest broke"),
    expect_no_error(suppressMessages(dlGeneric(srv$url, td2, verbose = 1))))
  expect_true(file.exists(file.path(td2, "k.txt")))
})

test_that("a digest that cannot be made keeps the download and does not fetch again", {
  skip_if_not_installed("httr2")
  testInit()
  b <- charToRaw("hello world, a file of some bytes\n")
  srv <- startTestHttpServer(b, name = "d.txt", etag = md5Etag(b), corruptFirst = 1L)
  on.exit(srv$stop(), add = TRUE)
  ## the first digest fails: no refetch
  td <- tempdir2(rndstr(1, 6))
  testthat::with_mocked_bindings(
    .dlDigest = function(...) NA_character_,
    expect_no_error(suppressMessages(dlGeneric(srv$url, td, verbose = 1))))
  expect_true(file.exists(file.path(td, "d.txt")))
  expect_identical(sum(grepl("^GET", readLines(srv$requests))), 1L)
  ## the second digest fails: the first copy stays, nothing is left beside it
  srv2 <- startTestHttpServer(b, name = "e.txt", etag = md5Etag(b), corruptFirst = 1L)
  on.exit(srv2$stop(), add = TRUE)
  td2 <- tempdir2(rndstr(1, 6))
  realDigest <- .dlDigest
  n <- 0L
  testthat::with_mocked_bindings(
    .dlDigest = function(...) { n <<- n + 1L; if (n == 1L) realDigest(...) else NA_character_ },
    expect_no_error(suppressMessages(dlGeneric(srv2$url, td2, verbose = 1))))
  expect_identical(list.files(td2, all.files = TRUE, no.. = TRUE), "e.txt")
})

## The sidecar says "these bytes have this md5", so it is written only for bytes that have it.
## A server whose ETag looks like a hash but is not the file's (a git blob hash, as Gitea and
## Hugging Face give) is recorded as an ETag only; later calls then do not download or digest again.
test_that("an ETag that is not the file's hash is recorded as an ETag, not as a hash", {
  skip_if_not_installed("httr2")
  testInit()
  body <- charToRaw("a file whose server ETag is not its hash\n")
  for (wrong in c(strrep("a", 32), strrep("b", 40))) {
    srv <- startTestHttpServer(body, name = "hash.txt", etag = paste0('"', wrong, '"'))
    on.exit(srv$stop(), add = TRUE)
    nGet <- function() sum(grepl("^GET", readLines(srv$requests)))
    for (withChecksums in c(TRUE, FALSE)) {
      td <- tempdir2(rndstr(1, 6))
      get <- function() suppressMessages(prepInputs(url = srv$url, destinationPath = td, fun = NA))
      get()
      if (!withChecksums) unlink(file.path(td, "CHECKSUMS.txt"))
      sidecar <- makeRemoteHashFile(srv$url, td, "hash.txt", "")
      expect_true(file.exists(sidecar))
      lines <- readLines(sidecar)
      expect_false(any(grepl("^(md5|sha1|sha256):", lines)))
      expect_true(paste0("etag:", '"', wrong, '"') %in% lines ||
                    paste0("etag:", wrong) %in% lines)
      n1 <- nGet()
      get()
      get()
      expect_identical(nGet(), n1)
    }
  }
})

test_that("a file that has the md5 the server gives gets the sidecar, and is not downloaded again", {
  skip_if_not_installed("httr2")
  testInit()
  body <- charToRaw("a file whose server ETag is its md5\n")
  md5 <- digest::digest(body, algo = "md5", serialize = FALSE)
  srv <- startTestHttpServer(body, name = "hash.txt", etag = paste0('"', md5, '"'))
  on.exit(srv$stop(), add = TRUE)
  td <- tempdir2(rndstr(1, 6))
  get <- function() suppressMessages(prepInputs(url = srv$url, destinationPath = td, fun = NA))
  nDigest <- 0L
  realDigest <- reproducible:::.digest
  testthat::local_mocked_bindings(.digest = function(...) {
    nDigest <<- nDigest + 1L
    realDigest(...)
  }, .package = "reproducible")
  get()
  ## the download check has digested the file; the sidecar does not digest it a second time
  expect_lte(nDigest, 5L)
  sidecar <- makeRemoteHashFile(srv$url, td, "hash.txt", "")
  expect_true(paste0("md5:", md5) %in% readLines(sidecar))
  n1 <- sum(grepl("^GET", readLines(srv$requests)))
  get()
  expect_identical(sum(grepl("^GET", readLines(srv$requests))), n1)
})

countDigests <- function(env = parent.frame()) {
  n <- new.env()
  n$n <- 0L
  realDigest <- reproducible:::.digest
  testthat::local_mocked_bindings(.digest = function(...) {
    n$n <- n$n + 1L
    realDigest(...)
  }, .package = "reproducible", .env = env)
  n
}

test_that("a file the remote has since changed (another size) gets no sidecar", {
  skip_if_not_installed("httr2")
  testInit()
  body <- charToRaw("a file that changes on the server after the download\n")
  md5 <- digest::digest(body, algo = "md5", serialize = FALSE)
  srv <- startTestHttpServer(body, name = "hash.txt", etag = paste0('"', md5, '"'))
  on.exit(srv$stop(), add = TRUE)
  realMeta <- reproducible:::getRemoteMetadata
  testthat::local_mocked_bindings(getRemoteMetadata = function(...) {
    m <- realMeta(...)
    m$fileSize <- as.numeric(m$fileSize) + 1
    m
  }, .package = "reproducible")
  td <- tempdir2(rndstr(1, 6))
  suppressMessages(prepInputs(url = srv$url, destinationPath = td, fun = NA))
  expect_false(file.exists(makeRemoteHashFile(srv$url, td, "hash.txt", "")))
})

test_that("a hash-like ETag that is not the file's hash costs no more digests than before", {
  skip_if_not_installed("httr2")
  testInit()
  body <- charToRaw("a file whose server ETag is not its hash\n")
  srv <- startTestHttpServer(body, name = "hash.txt", etag = paste0('"', strrep("a", 32), '"'))
  on.exit(srv$stop(), add = TRUE)
  n <- countDigests()
  suppressMessages(prepInputs(url = srv$url, destinationPath = tempdir2(rndstr(1, 6)), fun = NA))
  expect_lte(n$n, 6L) # origin/development: 6
})

test_that("a mismatch the download check did not see gets no sidecar, and the next call digests", {
  skip_if_not_installed("httr2")
  testInit()
  body <- charToRaw("a file with a real md5 ETag, but other bytes on disk\n")
  other <- charToRaw("some other bytes\n")
  md5 <- digest::digest(other, algo = "md5", serialize = FALSE)
  srv <- startTestHttpServer(body, name = "hash.txt", etag = paste0('"', md5, '"'))
  on.exit(srv$stop(), add = TRUE)
  ## as when the download check is skipped (a resumed download onto a stale part)
  testthat::local_mocked_bindings(.dlVerifyHash = function(...) invisible(), .package = "reproducible")
  td <- tempdir2(rndstr(1, 6))
  get <- function() suppressMessages(prepInputs(url = srv$url, destinationPath = td, fun = NA))
  get()
  expect_false(file.exists(makeRemoteHashFile(srv$url, td, "hash.txt", "")))
  unlink(file.path(td, "CHECKSUMS.txt"))
  n <- countDigests()
  get()
  expect_gt(n$n, 0L)
})

## A git-hash ETag (not the file's hash): later calls must not download or digest again, however
## the file reached its place: by the third call, it asks the server nothing.
laterCallsAreQuiet <- function(etag, name = "f.bin", body = as.raw(sample(0:255, 2000, TRUE)),
                               dropChecksums = TRUE) {
  srv <- startTestHttpServer(body, name = name, etag = etag)
  on.exit(srv$stop(), add = TRUE)
  td <- tempdir2(rndstr(1, 6))
  nReq <- function() sum(grepl("^(GET|HEAD)", readLines(srv$requests)))
  get <- function() suppressMessages(prepInputs(url = srv$url, destinationPath = td, fun = NA))
  get()
  get() # the second call may still look at the server once
  n1 <- nReq()
  if (dropChecksums) unlink(file.path(td, "CHECKSUMS.txt"))
  get()
  nReq() - n1
}

test_that("an upper-case hex ETag that is not the file's hash is recorded and trusted", {
  skip_if_not_installed("httr2")
  testInit()
  expect_identical(laterCallsAreQuiet(paste0('"', strrep("A", 32), '"')), 0L)
})

test_that("the ETag record survives a file with no extension (renamed after the download)", {
  skip_if_not_installed("httr2")
  testInit()
  d <- tempdir2(rndstr(1, 6))
  writeLines("some text", file.path(d, "a.txt"))
  zipFile <- file.path(d, "a.zip")
  skip_if(!nzchar(Sys.which("zip")), "no zip program")
  withr::with_dir(d, suppressWarnings(utils::zip(zipFile, "a.txt", flags = "-q")))
  body <- readBin(zipFile, "raw", file.size(zipFile)) # no extension in the url: it is guessed
  srv <- startTestHttpServer(body, name = "noext", etag = paste0('"', strrep("a", 32), '"'))
  on.exit(srv$stop(), add = TRUE)
  td <- tempdir2(rndstr(1, 6))
  suppressMessages(prepInputs(url = srv$url, destinationPath = td, fun = NA))
  sidecar <- list.files(td, pattern = "\\.hash$", all.files = TRUE, full.names = TRUE)
  expect_length(sidecar, 1L) # the file was renamed to noext.zip; the note went with it
  expect_false(any(grepl("^(md5|sha1|sha256):", readLines(sidecar))))
  expect_true(any(grepl("^etag:", readLines(sidecar))))
})
