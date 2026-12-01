test_that("dlGeneric works", {
  skip_on_cran()
  skip_if_not_installed("httr")
  testInit(needInternet = TRUE)
  url <- theEcozoneUrl
  noisyOutput <- capture.output({
    res <- skip_on_transient_http(dlGeneric(url, tempdir2(rndstr(1, 6))))
  })
  expect_true(file.exists(res$destFile))
  unlink(res$destFile)
})

test_that("dlGeneric without httr2 downloads in binary mode (#635)", {
  testInit()
  ## Without httr2, dlGeneric falls back to download.file(). In the default text
  ## mode, Windows writes every LF byte as CRLF, which corrupts binary files.
  mode <- NULL
  local_mocked_bindings(
    .requireNamespace = function(pkg, ...) FALSE,
    download.file = function(url, destfile, mode = "w", ...) {
      mode <<- mode
      file.create(destfile)
      0L
    }
  )
  dlGeneric("https://example.com/download?id=1", tmpdir,
            targetFile = "a.sqlite", applyRemap = FALSE, verbose = 0)
  expect_identical(mode, "wb")
})

test_that("prepInputs reads Google Drive spreadsheets", {
  skip_on_cran()
  skip_if_not_installed("googledrive")
  skip_if_not_releaseVer_Linux()
  testInit(needGoogleDriveAuth = TRUE)
  userDist <- skip_on_transient_http(prepInputs(
    url = "https://docs.google.com/spreadsheets/d/1fOikb83aOuLlFYIn6pjmC7Jydjcy77TH",
    targetFile = "userDist.csv",
    destinationPath = tempdir(),
    type = "spreadsheet",
    fun = "data.table::fread"
  ))
  expect_true(is(userDist, "data.table"))
})

test_that("dlGeneric retries a 618 (GitHub's expired signed redirect) from the original url", {
  skip_if_not_installed("httr2")
  testInit()
  srv <- startTestHttpServer(as.raw(1:200), expiredFirst = 1L)
  on.exit(srv$stop(), add = TRUE)
  res <- suppressMessages(dlGeneric(srv$url, tempdir2(rndstr(1, 6))))
  expect_identical(readBin(res$destFile, "raw", 300L), as.raw(1:200))
})
