test_that("a spurious EDEADLK from the file system is waited out, not an error", {
  d <- withr::local_tempdir()
  lf <- file.path(d, "x.lock")
  realLock <- .lockFile
  calls <- 0L
  testthat::local_mocked_bindings(
    .lockFile = function(...) {
      calls <<- calls + 1L
      if (calls == 1L) stop("Cannot lock file: Resource deadlock avoided", call. = FALSE)
      realLock(...)
    },
  )
  msgs <- testthat::capture_messages(locked <- acquireLockFile(lf, verbose = 3))
  expect_false(is.null(locked))
  expect_gte(calls, 2L)
  expect_equal(sum(grepl("deadlock", msgs)), 1L)
  releaseLockFile(locked)
  ## another error is still an error
  testthat::local_mocked_bindings(.lockFile = function(...) stop("something else"))
  expect_error(acquireLockFile(lf), "something else")
})
