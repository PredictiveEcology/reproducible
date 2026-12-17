## When the shared folder (reproducible.destinationPathShared) is destinationPath itself, an archive
## from a url sits in the url's own folder inside it. A call that found it only there (no copy at the
## top of destinationPath) put that folder in the path twice (`<dest>/<key>/<key>/data.zip`) and
## stopped with "targetFile appears to be misspecified".
test_that("an archive url works twice when the shared folder is destinationPath", {
  skip_on_cran()
  skip_if_not_installed("httr")
  skip_if_not_installed("curl")
  testInit(opts = list(reproducible.inputPaths = NULL))
  root <- checkPath(file.path(tmpdir, "www"), create = TRUE)
  writeLines("a,b\n1,2", file.path(tmpdir, "layer.csv"))
  withr::with_dir(tmpdir, utils::zip(file.path(root, "data.zip"), "layer.csv", flags = "-q"))
  srv <- startFileServer(root)
  on.exit(srv$stop(), add = TRUE)
  d <- checkPath(file.path(tmpdir, "dest"), create = TRUE)
  withr::local_options(reproducible.destinationPathShared = d)
  pp <- function() {
    capture.output(type = "output",
                   out <- preProcess(url = paste0(srv$url, "/data.zip"), destinationPath = d,
                                     fun = NA, verbose = -1))
    out
  }
  normal <- pp()
  ## as when another project, whose own destinationPath was elsewhere, filled the shared folder
  unlink(file.path(d, c("data.zip", "layer.csv")))
  expect_no_error(out <- pp())
  expect_identical(sort(normPath(out$targetFilePath)), sort(normPath(normal$targetFilePath)))
  expect_true(file.exists(file.path(d, "layer.csv")))
})
