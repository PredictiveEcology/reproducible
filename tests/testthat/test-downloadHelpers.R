## Unit tests for helpers in R/download.R that need no network.
##
## download.R is 53.9% covered and holds the largest block of uncovered lines in
## the package. Most of that is genuinely network-bound (dlGoogle, assessGoogle,
## download_resumable_httr2), but a handful of helpers are ordinary functions --
## duration formatting, HTML form parsing, interstitial detection, checksum-file
## editing -- that were untested only because they live in a file whose main
## paths need the internet.

test_that(".formatDuration renders h/m/s and rejects bad input", {
  testInit()

  expect_identical(.formatDuration(0), "0s")
  expect_identical(.formatDuration(45), "45s")
  ## Minutes and seconds are zero-padded so successive readings line up.
  expect_identical(.formatDuration(61), "1m01s")
  expect_identical(.formatDuration(599), "9m59s")
  expect_identical(.formatDuration(3661), "1h01m01s")
  expect_identical(.formatDuration(36000), "10h00m00s")
  ## Fractional seconds round rather than truncate.
  expect_identical(.formatDuration(59.6), "1m00s")

  ## Anything not a single finite non-negative number is "--" rather than an error,
  ## because this only ever decorates a progress message.
  expect_identical(.formatDuration(-1), "--")
  expect_identical(.formatDuration(NA_real_), "--")
  expect_identical(.formatDuration(Inf), "--")
  expect_identical(.formatDuration(numeric(0)), "--")
  expect_identical(.formatDuration(c(1, 2)), "--")
})

test_that(".parseGoogleConfirm extracts hidden form inputs", {
  testInit()

  f <- file.path(tmpdir, "interstitial.html")
  writeLines(c(
    '<html><body><form action="https://drive.usercontent.google.com/download">',
    '<input type="hidden" name="id" value="1AbC-dEf">',
    '<input type="hidden" name="export" value="download">',
    '<input type="hidden" name="confirm" value="t">',
    '<input type="hidden" name="uuid" value="abcd-1234">',
    '<input type="submit" value="Download anyway">',
    '</form></body></html>'
  ), f)

  out <- .parseGoogleConfirm(f)
  expect_type(out, "list")
  ## These four are what the download has to resubmit.
  expect_identical(out$id, "1AbC-dEf")
  expect_identical(out$export, "download")
  expect_identical(out$confirm, "t")
  expect_identical(out$uuid, "abcd-1234")
  ## An input with a value but no name contributes nothing.
  expect_false("" %in% names(out))

  ## No inputs -> empty list, not an error.
  f2 <- file.path(tmpdir, "plain.html")
  writeLines("<html><body>nothing here</body></html>", f2)
  expect_length(.parseGoogleConfirm(f2), 0L)

  ## Unreadable file is caught and treated as "no inputs".
  expect_length(suppressWarnings(.parseGoogleConfirm(file.path(tmpdir, "missing.html"))), 0L)
})

test_that(".looksLikeGoogleInterstitial distinguishes the HTML gate from a real payload", {
  testInit()

  gate <- file.path(tmpdir, "gate.html")
  writeLines(paste('<!DOCTYPE html><html><body>',
                   '<form action="https://drive.usercontent.google.com/download">',
                   'Google Drive can\'t perform a virus scan.</form></body></html>'), gate)
  expect_true(.looksLikeGoogleInterstitial(gate))

  ## HTML, but not Drive's gate -- must not be mistaken for one.
  other <- file.path(tmpdir, "other.html")
  writeLines("<html><body>some unrelated page</body></html>", other)
  expect_false(.looksLikeGoogleInterstitial(other))

  ## A real (binary) payload. Embedded NUL bytes are why the function reads raw
  ## and matches useBytes -- a plain grepl() here can trip locale translation.
  bin <- file.path(tmpdir, "payload.zip")
  writeBin(as.raw(c(0x50, 0x4b, 0x03, 0x04, 0x00, 0x00, 0xff, 0xfe, 0x00, 0x01)), bin)
  expect_false(.looksLikeGoogleInterstitial(bin))

  ## Absent and empty files are both "not an interstitial".
  expect_false(.looksLikeGoogleInterstitial(file.path(tmpdir, "nope.html")))
  empty <- file.path(tmpdir, "empty.html")
  file.create(empty)
  expect_false(.looksLikeGoogleInterstitial(empty))
})

test_that("purgeChecksums removes only the named files", {
  skip_if_not_installed("data.table")
  testInit()

  cf <- file.path(tmpdir, "CHECKSUMS.txt")
  data.table::fwrite(data.table::data.table(
    file     = c("a.tif", "b.tif", "c.tif"),
    checksum = c("aaa", "bbb", "ccc")
  ), cf)

  purgeChecksums(cf, "b.tif")

  out <- data.table::fread(cf)
  expect_identical(sort(out$file), c("a.tif", "c.tif"))
  expect_false("bbb" %in% out$checksum)

  ## Purging something absent leaves the file untouched rather than erroring.
  purgeChecksums(cf, "not-there.tif")
  expect_identical(nrow(data.table::fread(cf)), 2L)

  ## The result is still a CHECKSUMS.txt that Checksums() reads (whitespace-separated)
  cs <- Checksums(tmpdir, write = FALSE, checksumFile = cf)
  expect_true(all(c("a.tif", "c.tif") %in% cs$expectedFile))
})

test_that(".gdriveHasToken reports token state without erroring", {
  testInit()

  res <- .gdriveHasToken()
  expect_type(res, "logical")
  expect_length(res, 1L)
  expect_false(is.na(res))

  ## After an explicit deauth it must be FALSE -- this is the predicate the
  ## download path uses to decide between authenticated and anonymous access.
  if (requireNamespace("googledrive", quietly = TRUE)) {
    withr::defer(try(googledrive::drive_deauth(), silent = TRUE))
    try(googledrive::drive_deauth(), silent = TRUE)
    expect_false(.gdriveHasToken())
  }
})

test_that(".isRstudioServer is FALSE outside RStudio Server", {
  testInit()
  skip_if("tools:rstudio" %in% search(), "running inside RStudio")

  ## Plain R session (which is what CI and R CMD check are): no rstudio on the
  ## search path, so the answer is FALSE without consulting the API.
  expect_false(.isRstudioServer())
})

## ---------------------------------------------------------------------------
## .dirListingUrls() -- parsing an HTML directory index
##
## `prepInputs(url = <a directory>)` has to work out which files a remote
## directory holds. Servers render an index in whatever markup they like, so
## these fixtures are the real shapes seen in the wild, trimmed: Apache
## `mod_autoindex` (a table, with sort links and a parent link), nginx
## `autoindex` (markup starting at column 1), and a CDN that emits
## root-absolute hrefs. All are offline: the parser is a pure function.
## ---------------------------------------------------------------------------

test_that(".dirListingUrls reads an Apache mod_autoindex table", {
  html <- c(
    '<html><head><title>Index of /rasterDir</title></head><body>',
    '<h1>Index of /rasterDir</h1><table>',
    '<tr><th><a href="?C=N;O=D">Name</a></th><th><a href="?C=S;O=A">Size</a></th>',
    '<th><a href="?C=D;O=A">Description</a></th></tr>',
    '<tr><td><img alt="[PARENTDIR]"></td><td><a href="/">Parent Directory</a></td></tr>',
    '<tr><td><img alt="[   ]"></td><td><a href="elev.tif">elev.tif</a></td><td>12K</td></tr>',
    '<tr><td><img alt="[   ]"></td><td><a href="elev.tif.aux.xml">elev.tif.aux.xml</a></td><td>1K</td></tr>',
    '<tr><td><img alt="[DIR]"></td><td><a href="sub/">sub/</a></td></tr>',
    '</table></body></html>')
  out <- .dirListingUrls(html, "https://example.org/rasterDir/")

  ## the two files, and nothing else: not the parent link, not the `?C=` sort
  ## links (which the old regex returned as a file called "?C=D;O=A"), not the
  ## subdirectory
  expect_identical(names(out), c("elev.tif", "elev.tif.aux.xml"))
  expect_identical(unname(out[["elev.tif"]]), "https://example.org/rasterDir/elev.tif")
})

test_that(".dirListingUrls reads an nginx autoindex", {
  ## nginx puts the anchor at the start of the line. The previous parser
  ## required at least one character before `<a`, so it returned nothing at all
  ## for every nginx server.
  html <- c("<html><head><title>Index of /download/</title></head><body>",
            "<h1>Index of /download/</h1><hr><pre><a href=\"../\">../</a>",
            "<a href=\"nginx-1.0.0.tar.gz\">nginx-1.0.0.tar.gz</a>   01-Jan-2026 00:00   1000000",
            "<a href=\"nginx-1.0.1.tar.gz\">nginx-1.0.1.tar.gz</a>   02-Jan-2026 00:00   1000001",
            "</pre><hr></body></html>")
  out <- .dirListingUrls(html, "http://nginx.example/download/")

  expect_identical(names(out), c("nginx-1.0.0.tar.gz", "nginx-1.0.1.tar.gz"))
  expect_identical(unname(out[[1]]), "http://nginx.example/download/nginx-1.0.0.tar.gz")
})

test_that(".dirListingUrls resolves root-absolute and protocol-relative hrefs", {
  ## A CDN (jsDelivr is the case that matters here) links each file by an
  ## absolute path, not a bare name, so the urls cannot be built by pasting the
  ## name onto the directory.
  html <- c('<a href="https://www.example.net/about">About</a>',
            '<a href="/gh/o/r@abc/ex/dir/">../</a>',
            '<a href="/gh/o/r@abc/ex/dir/a.tif">a.tif</a>',
            '<a href="//cdn.example.net/gh/o/r@abc/ex/dir/b.tif">b.tif</a>',
            '<a href="/gh/o/r@abc/ex/other/c.tif">c.tif</a>')
  out <- .dirListingUrls(html, "https://cdn.example.net/gh/o/r@abc/ex/dir/")

  ## a.tif by origin + path; b.tif by scheme + //host; the off-site link and
  ## `c.tif` (a different directory) are both dropped, as is the self link
  expect_identical(names(out), c("a.tif", "b.tif"))
  expect_identical(unname(out[["a.tif"]]), "https://cdn.example.net/gh/o/r@abc/ex/dir/a.tif")
  expect_identical(unname(out[["b.tif"]]), "https://cdn.example.net/gh/o/r@abc/ex/dir/b.tif")
})

test_that(".dirListingUrls tolerates quoting, case, spacing and a missing slash", {
  html <- c("<A HREF = 'one.tif'>one.tif</A>",
            '<a  href="two.tif">two.tif</a>',
            '<a href="#top">top</a>',
            '<a href="">empty</a>',
            '<a href="one.tif">one.tif again</a>')
  ## no trailing slash on the directory: it should still be treated as one
  out <- .dirListingUrls(html, "https://example.org/d")

  expect_identical(names(out), c("one.tif", "two.tif")) # deduplicated, anchors dropped
  expect_identical(unname(out[["two.tif"]]), "https://example.org/d/two.tif")
})

test_that(".dirListingUrls returns an empty result for a listing of only directories", {
  html <- c('<a href="../">Parent Directory</a>',
            '<a href="alpha/">alpha/</a>',
            '<a href="beta/">beta/</a>')
  out <- .dirListingUrls(html, "https://example.org/pub/")

  expect_length(out, 0L)
})

## ---------------------------------------------------------------------------
## isDirectory(probe = TRUE) and .remoteSiblings()
## ---------------------------------------------------------------------------

test_that("isDirectory(probe = FALSE) is unchanged and needs no network", {
  testInit()
  ## the offline contract every other caller relies on
  expect_true(isDirectory(tempdir()))
  expect_false(isDirectory("https://example.org/pub", mustExist = FALSE))
  expect_true(isDirectory("https://example.org/pub/", mustExist = FALSE))
  expect_length(isDirectory(character(0)), 0L)
  expect_error(isDirectory(1), "must be character")
})

test_that("isDirectory(probe = TRUE) decides a file offline, by its extension", {
  testInit()
  ## A last segment with an extension is a file; no request is made, so this
  ## holds with or without a network.
  expect_false(isDirectory("https://example.invalid/d/x.tif",
                           mustExist = FALSE, probe = TRUE, verbose = 0))
  ## A trailing slash still short-circuits to TRUE without asking anyone.
  expect_true(isDirectory("https://example.invalid/d/",
                          mustExist = FALSE, probe = TRUE, verbose = 0))
})

test_that("isDirectory(probe = TRUE) recognises a directory url with no trailing slash", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_not_installed("httr2")
  skip_if_offline()
  testInit()

  ## Apache and nginx both answer a slash-less directory with 301 -> url + "/".
  ## Without the probe these are all FALSE, which is what made `prepInputs()`
  ## treat a directory as a file whenever the caller omitted the slash.
  noSlash <- sub("/$", "", theDirListingUrl)
  expect_true(isDirectory(noSlash, mustExist = FALSE, probe = TRUE, verbose = 0))
  expect_false(isDirectory(noSlash, mustExist = FALSE)) # unchanged without probe

  ## A real file on the same host stays FALSE.
  expect_false(isDirectory(paste0(theDirListingUrl, "SCANFI_small.tif"),
                           mustExist = FALSE, probe = TRUE, verbose = 0))
})

test_that(".remoteSiblings declines when the caller was explicit", {
  testInit()
  ## "none", NA and a named vector are all the caller saying exactly what they
  ## want, so there is nothing to infer and no request to make. (`NULL` is NOT
  ## in this list: unspecified means "similar" beside a url -- see below.)
  expect_length(.remoteSiblings("https://example.invalid/d/x.tif", "x.tif", "none"), 0L)
  expect_length(.remoteSiblings("https://example.invalid/d/x.tif", "x.tif", NA), 0L)
  expect_length(.remoteSiblings("https://example.invalid/d/x.tif", "x.tif",
                                c("a.dbf", "b.prj")), 0L)
})

test_that(".remoteSiblings does not probe extensions on the deny-list", {
  testInit()
  ## The deny-list decides whether spending requests is worthwhile; it is not a
  ## list of what is eligible. A format missing from it is still probed -- the
  ## failure mode is a little latency, never a silently dropped companion.
  withr::local_options(reproducible.sidecarProbeSkip = c("csv", "rds"))
  ## `.csv` is denied, so this returns without touching the network at all --
  ## which is why it can assert against an unresolvable host.
  expect_length(.remoteSiblings("https://example.invalid/d/x.csv", "x.csv", "similar"), 0L)
  ## An empty candidate list is the other way to spend nothing.
  withr::local_options(reproducible.sidecarCandidates = list())
  expect_length(.remoteSiblings("https://example.invalid/d/x.tif", "x.tif", "similar"), 0L)
})

test_that(".remoteSiblings never returns an archive as a companion of a plain file", {
  testInit()
  skip_if_not_installed("curl"); skip_if_not_installed("httr2")
  ## A listable parent whose index holds the target, two true sidecars, and three
  ## archives that merely share the stem. Fetched, those archives are treated as
  ## archives to extract from each other -- LandR CI died in exactly that way on
  ## tati-micheletti/host/data/rasterTest.{tif,rar,tar,zip}.
  html <- paste0('<a href="rasterTest.', c("tif", "tfw", "tif.aux.xml", "zip", "rar", "tar"),
                 '">x</a>', collapse = "\n")
  testthat::local_mocked_bindings(.readUrlLines = function(...) html, .package = "reproducible")
  sibs <- .remoteSiblings("https://example.org/d/rasterTest.tif", "rasterTest.tif", "similar",
                          verbose = -1)
  expect_setequal(names(sibs), c("rasterTest.tfw", "rasterTest.tif.aux.xml"))
})

test_that(".remoteSiblings does not look beside an archive for the files inside it", {
  testInit()
  skip_if_not_installed("curl"); skip_if_not_installed("httr2")
  ## A host that will not list its directory and answers every name it is asked
  ## for, as NFIS does with its "File Not Found" page. Beside a plain file url
  ## every candidate comes back. Beside an archive url whose target is inside
  ## it, none may: the target's companions come out of the archive.
  testthat::local_mocked_bindings(
    .readUrlLines = function(...) stop("not listable"),
    .urlHeadOK = function(url) TRUE,
    .package = "reproducible"
  )
  withr::local_options(reproducible.sidecarCandidates = list(append = ".aux.xml", replace = ".prj"))
  plain <- .remoteSiblings("https://example.invalid/d/x.tif", "x.tif", "similar", verbose = -1)
  expect_setequal(names(plain), c("x.tif.aux.xml", "x.prj"))
  expect_length(.remoteSiblings("https://example.invalid/d/x.zip", "x.tif", "similar",
                                verbose = -1), 0L)
  expect_length(.remoteSiblings("https://example.invalid/d/x.zip?dl=1", "x.tif", "similar",
                                verbose = -1), 0L)
})

test_that(".urlHeadOK counts an HTML page as missing unless an HTML file was asked for", {
  testInit()
  skip_if_not_installed("httr2", "1.1.0")
  ## NFIS answers a missing file with a 302 to an HTML "File Not Found" page
  ## that answers 200. httr2 follows the redirect, so a HEAD sees 200 text/html.
  answer <- function(status, type) {
    function(req) httr2::response(status_code = status, url = req$url, method = "HEAD",
                                  headers = paste0("Content-Type: ", type))
  }
  httr2::local_mocked_responses(answer(200L, "text/html; charset=UTF-8"))
  expect_false(.urlHeadOK("https://example.invalid/d/x.tif.aux.xml"))
  expect_false(.urlHeadOK("https://example.invalid/d/x.prj"))
  expect_true(.urlHeadOK("https://example.invalid/d/index.html"))
  httr2::local_mocked_responses(answer(200L, "application/xml"))
  expect_true(.urlHeadOK("https://example.invalid/d/x.tif.aux.xml"))
  httr2::local_mocked_responses(answer(404L, "text/plain"))
  expect_false(.urlHeadOK("https://example.invalid/d/x.prj"))
})

test_that(".remoteSiblings finds the sidecars beside a file url", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_not_installed("httr2")
  skip_if_offline()
  testInit()

  ## The parent here is listable, so the real names come back -- which is how
  ## both naming conventions are covered without a hard-coded list.
  sibs <- .remoteSiblings(paste0(theDirListingUrl, "luxSmall/luxSmall.shp"),
                          targetFile = "luxSmall.shp", alsoExtract = "similar",
                          verbose = 0)
  expect_setequal(names(sibs),
                  c("luxSmall.cpg", "luxSmall.dbf", "luxSmall.prj", "luxSmall.shx"))
  expect_false("luxSmall.shp" %in% names(sibs)) # the target itself is not a sibling
})

test_that(".listableParent rewrites GitHub raw urls, and only those", {
  testInit()
  withr::local_options(reproducible.githubListingBase = "https://cdn.jsdelivr.net/gh/")
  ## every raw form GitHub serves, including the refs/ prefixes
  expect_identical(.listableParent("https://github.com/O/R/raw/refs/heads/main/a/b/"),
                   "https://cdn.jsdelivr.net/gh/O/R@main/a/b/")
  expect_identical(.listableParent("https://github.com/O/R/raw/main/a/b/"),
                   "https://cdn.jsdelivr.net/gh/O/R@main/a/b/")
  expect_identical(.listableParent("https://raw.githubusercontent.com/O/R/main/a/b/"),
                   "https://cdn.jsdelivr.net/gh/O/R@main/a/b/")
  expect_identical(.listableParent("https://github.com/O/R/raw/refs/tags/v1.0/a/"),
                   "https://cdn.jsdelivr.net/gh/O/R@v1.0/a/")
  ## anything else is left alone -- no other host gets redirected anywhere
  expect_identical(.listableParent("https://example.org/pub/"), "https://example.org/pub/")
  expect_identical(.listableParent("https://github.com/O/R/tree/main/a/"),
                   "https://github.com/O/R/tree/main/a/")
})

test_that("the GitHub listing index can be switched off entirely", {
  testInit()
  ## The index is a convenience, not a requirement: with it off, a GitHub url is
  ## never rewritten and nothing contacts the CDN. The sidecar search then falls
  ## back to probing by name, which is slower but reaches the same answer.
  withr::local_options(reproducible.githubListingBase = NULL)
  expect_identical(.listableParent("https://github.com/O/R/raw/main/a/"),
                   "https://github.com/O/R/raw/main/a/")
  withr::local_options(reproducible.githubListingBase = "")
  expect_identical(.listableParent("https://github.com/O/R/raw/main/a/"),
                   "https://github.com/O/R/raw/main/a/")
})

test_that("the url log records the index request and the sidecars", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_not_installed("httr2")
  skip_if_offline()
  testInit("terra")

  ## The log is the record of what a session reached out to. Two of the accesses
  ## here are ones the caller never named -- an index on another host, and a
  ## sidecar found through it -- which is precisely why they have to appear.
  target <- paste0(theDirListingUrl, "luxSmall/luxSmall.shp")
  fns <- function() vapply(prepInputsLog(), function(r) r$fn, character(1))

  clearUrlLog()
  d1 <- checkPath(file.path(tmpdir, "logOn"), create = TRUE)
  invisible(suppressWarnings(prepInputs(url = target, destinationPath = d1,
                                        fun = "terra::vect")))
  expect_true(any(grepl("similar", fns()))) # the companions it pulled in

  ## With the index switched off nothing should claim to have used one.
  clearUrlLog()
  withr::local_options(reproducible.githubListingBase = NULL)
  d2 <- checkPath(file.path(tmpdir, "logOff"), create = TRUE)
  invisible(suppressWarnings(prepInputs(url = target, destinationPath = d2,
                                        fun = "terra::vect")))
  expect_false(any(grepl("directory index", fns())))
})
