test_that(".wrap and .unwrap generics fix only obj and ...", {
  ## Packages that extend these generics (SpaDES.core) define methods with
  ## their own argument names, e.g. `cachePath` in SpaDES.core 3.2.1 and
  ## `filebackedPath` later. A generic with more formals makes R CMD check
  ## warn on whichever version does not match.
  expect_identical(names(formals(.wrap)), c("obj", "..."))
  expect_identical(names(formals(.unwrap)), c("obj", "..."))
})
