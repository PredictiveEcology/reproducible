## Coverage for .archiveExtractBinary() (R/prepInputs.R), which locates a 7z or
## unrar binary for the archive formats base R cannot handle.
##
## The Windows lookup -- Sys.which("7z.exe"), then a recursive search of
## "C:/Program Files", then of the SystemRoot volume -- is unreachable on the
## CI/dev platforms where coverage is measured. isWindows() is mockable, which
## is what makes it testable at all; see the isWindows/isUnix helpers.
##
## Being the first caller of this function on macOS and Windows is what turned
## up two latent bugs: `apt` was being invoked on macOS (the guard admitted it),
## and `list.files()` returning MORE than one match on a real Windows runner
## made `x == "" || length(x) == 0` error with "'length = 2' in coercion to
## 'logical(1)'". Both are fixed; these tests are what keep them fixed.
##
## No network, no Drive.

test_that(".archiveExtractBinary finds a system binary when one is installed", {
  skip_if_not(nzchar(Sys.which("7z")) || nzchar(Sys.which("unrar")),
              "no 7z/unrar binary to find")
  testInit()

  ## The contract: an absolute path to something usable, or NULL. Never "".
  ## Where 7z is the binary found, this also walks the RAR-codec advisory. That
  ## used to shell out to `apt`, which errors wherever apt is absent (Fedora,
  ## macOS) -- it now asks `7z i` instead, so this runs on every platform.
  out <- .archiveExtractBinary(verbose = 0)
  expect_true(is.null(out) || (is.character(out) && nzchar(out)))
  if (!is.null(out)) expect_true(file.exists(out))
})

test_that(".archiveExtractBinary walks the Windows lookup without erroring", {
  testInit()

  ## isWindows() selects the Windows lookup; Sys.which returning "" is what makes that lookup
  ## necessary (the dev machine has 7z on PATH). list.files() is mocked too: on a real Windows
  ## runner the lookup searches all of "C:/Program Files" and then the system drive, which took
  ## about 5 minutes of the CI time limit.
  lookup <- function(found) {
    testthat::with_mocked_bindings(
      testthat::with_mocked_bindings(
        suppressMessages(.archiveExtractBinary(verbose = 0)),
        Sys.which = function(names) stats::setNames(rep("", length(names)), names),
        list.files = function(...) found,
        .package = "base"),
      isWindows = function() TRUE)
  }

  ## The contract is a SINGLE usable path, or NULL -- never "" (callers use is.null(), and an
  ## empty string reads as a valid path) and never a vector. A real Windows runner has both
  ## 7z.exe and unrar.exe under Program Files, and two matches used to make
  ## `x == "" || length(x) == 0` fail with "'length = 2' in coercion to 'logical(1)'".
  two <- c("C:/Program Files/7-Zip/7z.exe", "C:/Program Files/WinRAR/unrar.exe")
  expect_identical(lookup(two), two[1])

  ## Nothing found in either place: NULL
  expect_null(lookup(character()))
})

test_that(".archiveExtractBinary returns NULL on unix when no binary exists", {
  testInit()

  ## Same not-found outcome via the non-Windows branch, which additionally
  ## messages about installing p7zip.
  out <- suppressMessages(testthat::with_mocked_bindings(
    testthat::with_mocked_bindings(
      .archiveExtractBinary(verbose = 0),
      Sys.which = function(names) stats::setNames(rep("", length(names)), names),
      .package = "base"),
    isWindows = function() FALSE))

  expect_null(out)
})

test_that(".archiveExtractBinary never shells out to a package manager", {
  testInit()

  ## The Fedora regression: `system(..., intern = TRUE)` *errors* when the
  ## command does not exist, so probing for a binary that may be absent (`apt`)
  ## turned a cosmetic advisory into a check ERROR. Nothing here may do that.
  fnBody <- paste(deparse(reproducible:::.archiveExtractBinary), collapse = "\n")
  expect_false(grepl("\"apt\b", fnBody))
  expect_false(grepl("yum |dnf |brew ", fnBody))

  ## and it must survive a PATH with none of the binaries on it. list.files() is mocked: on a
  ## real Windows runner an empty PATH sends the lookup through all of "C:/Program Files" and
  ## then the system drive, which took about 8 minutes of CI time.
  withr::with_path(character(0), action = "replace", {
    testthat::with_mocked_bindings(
      expect_error(.archiveExtractBinary(verbose = 0), NA),
      list.files = function(...) character(),
      .package = "base")
  })
})

test_that("archive-binary advice lives in .message, not inline", {
  ## messages are centralised so tests can assert on them without copy/paste
  m <- reproducible:::.message
  expect_true(nzchar(m$sevenZipNoRarTxt))
  expect_true(nzchar(m$missingUnrarTxt))

  ## every platform we advise is named exactly once, in one place
  for (mgr in c("apt install", "yum install", "brew install")) {
    expect_equal(lengths(regmatches(m$installArchiveBinary,
                                    gregexpr(mgr, m$installArchiveBinary, fixed = TRUE))), 1L)
  }

  ## both advisories reuse that one block rather than restating it
  expect_true(grepl(m$installArchiveBinary, m$sevenZipNoRar(), fixed = TRUE))
  expect_true(grepl(m$installArchiveBinary, m$missingUnrar(), fixed = TRUE))
  expect_false(grepl(m$installArchiveBinary, m$missingUnrar(withInstall = FALSE), fixed = TRUE))
})
