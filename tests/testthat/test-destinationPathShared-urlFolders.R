## #725: in the shared folder (reproducible.destinationPathShared), a directory url and a Google
## Drive folder are keyed by the folder's url, as #724 keys a file by its url, so two folders
## holding a file of one name never hand one's copy to the other. Companion files fetched beside
## a plain file url (`.remoteSiblings()`) go in that url's folder with it.

## `files`: a named list, file name -> content, written into `<root>/<sub>/`
serveFiles <- function(root, sub, files) {
  d <- checkPath(file.path(root, sub), create = TRUE)
  for (nm in names(files)) writeLines(files[[nm]], file.path(d, nm))
  invisible(d)
}

## the folder in `shared` that holds a given file name, one per url
sharedCopies <- function(shared, name)
  list.files(shared, pattern = paste0("^", gsub(".", "\\.", name, fixed = TRUE), "$"),
             recursive = TRUE, full.names = TRUE)

test_that("a directory url has its own folder in the shared folder (#725)", {
  skip_on_cran()
  skip_if_not_installed("httr")
  skip_if_not_installed("curl")
  testInit(opts = list(reproducible.inputPaths = NULL))
  root <- checkPath(file.path(tmpdir, "www"), create = TRUE)
  serveFiles(root, "A", list("layer.csv" = "from A", "layer.txt" = "A companion"))
  serveFiles(root, "B", list("layer.csv" = "from B", "layer.txt" = "B companion"))
  srv <- startFileServer(root)
  on.exit(srv$stop(), add = TRUE)
  shared <- checkPath(file.path(tmpdir, "shared"), create = TRUE)
  withr::local_options(reproducible.destinationPathShared = shared)
  pp <- function(sub, d)
    capture.output(type = "output",
                   preProcess(url = paste0(srv$url, "/", sub, "/"), targetFile = "layer.csv",
                              alsoExtract = "none", destinationPath = d, fun = NA, verbose = -1))
  dA <- file.path(tmpdir, "pA"); dB <- file.path(tmpdir, "pB")
  pp("A", dA)
  pp("B", dB)
  expect_identical(readLines(file.path(dA, "layer.csv")), "from A")
  expect_identical(readLines(file.path(dB, "layer.csv")), "from B")
  expect_length(sharedCopies(shared, "layer.csv"), 2L)
  expect_false(file.exists(file.path(shared, "layer.csv"))) # nothing flat in the root

  ## a third project asking for A's folder takes it from the shared folder, with no download
  gets <- function() sum(grepl("^GET /A/layer.csv", readLines(srv$log)))
  before <- gets()
  dA2 <- file.path(tmpdir, "pA2")
  pp("A", dA2)
  expect_identical(readLines(file.path(dA2, "layer.csv")), "from A")
  expect_identical(gets(), before)
})

test_that("a flat copy in the shared root is not used for a directory url it did not come from (#725)", {
  skip_on_cran()
  skip_if_not_installed("httr")
  skip_if_not_installed("curl")
  testInit(opts = list(reproducible.inputPaths = NULL))
  root <- checkPath(file.path(tmpdir, "www"), create = TRUE)
  serveFiles(root, "A", list("layer.csv" = "from A"))
  srv <- startFileServer(root)
  on.exit(srv$stop(), add = TRUE)
  shared <- checkPath(file.path(tmpdir, "shared"), create = TRUE)
  ## what an earlier version left: another folder's layer.csv flat in the root, with its row
  writeLines("someone else's", file.path(shared, "layer.csv"))
  Checksums(path = shared, write = TRUE, files = "layer.csv", verbose = -1)
  withr::local_options(reproducible.destinationPathShared = shared)
  d <- file.path(tmpdir, "p")
  capture.output(type = "output",
                 preProcess(url = paste0(srv$url, "/A/"), targetFile = "layer.csv",
                            alsoExtract = "none", destinationPath = d, fun = NA, verbose = -1))
  expect_identical(readLines(file.path(d, "layer.csv")), "from A")
  expect_identical(readLines(file.path(shared, "layer.csv")), "someone else's") # left alone
})

test_that("a Google Drive folder has its own folder in the shared folder (#725)", {
  skip_if_not_installed("googledrive")
  testInit(opts = list(reproducible.inputPaths = NULL))
  urlA <- "https://drive.google.com/drive/folders/1AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
  urlB <- "https://drive.google.com/drive/folders/1BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB"
  shared <- checkPath(file.path(tmpdir, "shared"), create = TRUE)
  withr::local_options(reproducible.destinationPathShared = shared)
  ## what an earlier version left: some folder's layer.csv flat in the root
  writeLines("someone else's", file.path(shared, "layer.csv"))
  ## each folder holds a layer.csv; its content says which folder it came from and which fetch
  fetches <- 0L
  local_mocked_bindings(
    isGoogleDriveDirectory = function(...) TRUE,
    assessGoogle = function(url, destinationPath, ...) file.path(destinationPath, "layer.csv"),
    .driveDirRemap = function(...) NA_character_,
    .gdriveLsFolder = function(url) data.frame(name = "layer.csv", id = paste0("id-", url),
                                               stringsAsFactors = FALSE),
    dlGoogle = function(url, destinationPath, ...) {
      checkPath(destinationPath, create = TRUE)
      f <- file.path(destinationPath, "layer.csv")
      fetches <<- fetches + 1L
      writeLines(paste(sub("^id-.*/folders/1(.).*$", "folder \\1", url), fetches), f)
      list(destFile = f, needChecksums = 0)
    }
  )
  pp <- function(url, d, purge = FALSE)
    capture.output(type = "output",
                   preProcess(url = url, targetFile = "layer.csv", alsoExtract = "none",
                              destinationPath = d, fun = NA, purge = purge, verbose = -1))
  dA <- file.path(tmpdir, "pA"); dB <- file.path(tmpdir, "pB")
  pp(urlA, dA)
  pp(urlB, dB)
  expect_identical(readLines(file.path(dA, "layer.csv")), "folder A 1")
  expect_identical(readLines(file.path(dB, "layer.csv")), "folder B 2")
  expect_identical(readLines(file.path(shared, "layer.csv")), "someone else's")
  expect_length(sharedCopies(shared, "layer.csv"), 3L) # the flat one and one per folder

  ## purge = 7 on one folder replaces that folder's copy in the shared folder, not the others
  pp(urlA, dA, purge = 7)
  expect_identical(readLines(file.path(dA, "layer.csv")), "folder A 3")
  stashed <- vapply(sharedCopies(shared, "layer.csv"), function(p) readLines(p), "")
  expect_setequal(unname(stashed), c("folder A 3", "folder B 2", "someone else's"))
})

test_that("a raster's companions fetched beside its url land in that url's shared folder (#725)", {
  skip_on_cran()
  skip_if_not_installed("httr2")
  skip_if_not_installed("curl")
  testInit(opts = list(reproducible.inputPaths = NULL))
  root <- checkPath(file.path(tmpdir, "www"), create = TRUE)
  ## the server will not list these directories, so the companions are found by asking for them
  ## by name (HEAD 200 / 404)
  local_mocked_bindings(.readUrlLines = function(...) stop("not listable"))
  withr::local_options(reproducible.sidecarCandidates = list(append = ".aux.xml", replace = ".prj"))
  serveFiles(root, "A", list("x.tif" = "tif A", "x.tif.aux.xml" = "aux A", "x.prj" = "prj A"))
  serveFiles(root, "B", list("x.tif" = "tif B", "x.tif.aux.xml" = "aux B", "x.prj" = "prj B"))
  srv <- startFileServer(root)
  on.exit(srv$stop(), add = TRUE)
  shared <- checkPath(file.path(tmpdir, "shared"), create = TRUE)
  withr::local_options(reproducible.destinationPathShared = shared)
  pp <- function(sub, d)
    capture.output(type = "output",
                   preProcess(url = paste0(srv$url, "/", sub, "/x.tif"), targetFile = "x.tif",
                              archive = NA, fun = NA, destinationPath = d, verbose = -1))
  dA <- file.path(tmpdir, "pA"); dB <- file.path(tmpdir, "pB")
  pp("A", dA)
  pp("B", dB)
  for (x in c("A", "B")) {
    d <- get(paste0("d", x))
    expect_identical(readLines(file.path(d, "x.tif")), paste("tif", x))
    expect_identical(readLines(file.path(d, "x.tif.aux.xml")), paste("aux", x))
    expect_identical(readLines(file.path(d, "x.prj")), paste("prj", x))
  }
  ## in the shared folder, each url's folder holds its own x.tif and its companions together
  tifs <- sharedCopies(shared, "x.tif")
  expect_length(tifs, 2L)
  for (tif in tifs) {
    who <- sub("tif ", "", readLines(tif))
    expect_identical(readLines(file.path(dirname(tif), "x.tif.aux.xml")), paste("aux", who))
    expect_identical(readLines(file.path(dirname(tif), "x.prj")), paste("prj", who))
  }
  expect_false(file.exists(file.path(shared, "x.tif")))
  expect_false(file.exists(file.path(shared, "x.prj")))
})

test_that("purge = 7 on a Drive folder replaces that folder's stashed copies, not a flat one (#725)", {
  skip_if_not_installed("googledrive")
  testInit(opts = list(reproducible.inputPaths = NULL))
  url <- "https://drive.google.com/drive/folders/1AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
  shared <- checkPath(file.path(tmpdir, "shared"), create = TRUE)
  withr::local_options(reproducible.destinationPathShared = shared)
  folderStash <- checkPath(.sharedDirsFor(shared, NULL, url), create = TRUE)
  writeLines("someone else's", file.path(shared, "layer.csv"))
  writeLines("old", file.path(folderStash, "layer.csv"))
  local_mocked_bindings(
    isGoogleDriveDirectory = function(...) TRUE,
    .driveDirRemap = function(...) NA_character_,
    .gdriveLsFolder = function(url) data.frame(name = "layer.csv", id = "id-layer",
                                               stringsAsFactors = FALSE),
    dlGoogle = function(url, destinationPath, ...) {
      checkPath(destinationPath, create = TRUE)
      f <- file.path(destinationPath, "layer.csv")
      writeLines("new", f)
      list(destFile = f, needChecksums = 0)
    }
  )
  dest <- checkPath(file.path(tmpdir, "dest"), create = TRUE)
  downloadRemote(url = url, archive = NULL, targetFile = "layer.csv",
                 checkSums = .emptyChecksumsResult, fileToDownload = NULL,
                 messSkipDownload = "", destinationPath = dest, overwrite = FALSE,
                 needChecksums = 0, .tempPath = tempdir2(rndstr(1, 6)), preDigest = NULL,
                 alsoExtract = "none", purge = 7, verbose = 0)
  expect_identical(readLines(file.path(dest, "layer.csv")), "new")
  expect_identical(readLines(file.path(folderStash, "layer.csv")), "new")
  expect_identical(readLines(file.path(shared, "layer.csv")), "someone else's")
})
