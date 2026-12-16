## linkOrCopy() keeps a target that already holds the same bytes, and links nothing. It still said
## "Hardlinked version of file(s) created:" with no files, so test-prepInputs.R's "options inputPaths",
## which counts that message, failed whenever an earlier step had left identical files in place.

test_that("linkOrCopy() does not report a hard link when every target is kept", {
  skip_on_os("windows") # hard links into a temp dir are not reliable there
  d <- withr::local_tempdir()
  from <- file.path(d, "a.txt")
  to <- file.path(d, "sub", "a.txt")
  writeLines("same", from)
  dir.create(dirname(to))
  mess <- capture_messages(linkOrCopy(from, to, verbose = 2))
  expect_identical(sum(grepl("Hardlinked.*:", mess)), 1L) # linked
  mess <- capture_messages(linkOrCopy(from, to, verbose = 2))
  expect_identical(sum(grepl("Hardlinked.*:", mess)), 0L) # already there and identical: kept
  expect_true(any(grepl("identical; keeping", mess)))
})
