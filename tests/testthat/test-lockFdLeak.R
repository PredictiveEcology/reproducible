## CRAN filelock 1.0.3 left one file descriptor open each time lock() failed (r-lib/filelock#58), so
## acquireLockFile() waiting a long time on a busy lock (it retries) used up the process's descriptors.
## .lockFile() is the vendored, fixed version: failed attempts must leave the descriptor count alone.
test_that("failed attempts to take a lock held by another process do not leak file descriptors", {
  skip_on_cran()
  skip_if_not(dir.exists("/proc/self/fd"), "needs /proc/self/fd")
  tmpdir <- withr::local_tempdir()
  lf <- file.path(tmpdir, "busy.lock")
  held <- paste0(lf, ".held")
  release <- paste0(lf, ".release")
  script <- file.path(tmpdir, "holder.R")
  ## a separate process holds the lock (locks in one process do not conflict with each other)
  writeLines(c(
    childProcessPreamble(),
    sprintf('l <- reproducible:::.lockFile("%s", timeout = 0)', lf),
    sprintf('file.create("%s")', held),
    sprintf('for (i in 1:1200) if (file.exists("%s")) break else Sys.sleep(0.1)', release),
    'reproducible:::.unlockFile(l)'
  ), script)
  system2(file.path(R.home("bin"), "Rscript"), shQuote(script), stdout = FALSE, stderr = FALSE, wait = FALSE)
  withr::defer(file.create(release)) # lets the holder end, also if the test fails
  for (i in 1:600) if (file.exists(held)) break else Sys.sleep(0.1)
  skip_if_not(file.exists(held), "the background process did not get the lock")

  nFds <- function() length(list.files("/proc/self/fd"))
  before <- nFds()
  for (i in 1:50) expect_null(.lockFile(lf, timeout = 0))
  for (i in 1:10) expect_null(.lockFile(lf, timeout = 20))
  expect_identical(nFds(), before)
})
