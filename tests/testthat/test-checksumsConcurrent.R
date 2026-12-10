## CHECKSUMS.txt is read, merged and written back by every process that adds rows to it. Many
## processes share one when they download into one folder, e.g. the shared folder of
## reproducible.destinationPathShared. Each write was safe (a temporary file renamed over), but
## nothing kept two read-merge-writes apart, so one process's rows were lost: 11,000 files
## downloaded by 8 workers into one shared folder left 365 rows.
##
## NB the workers `require("reproducible")`, so this exercises the *installed* package (see
## test-cluster-lock-per-key.R).

test_that("rows appended to one CHECKSUMS.txt by two processes at once are all kept", {
  skip_on_cran()
  skip_if_not_installed("parallel")
  testInit("parallel")
  nWorkers <- min(2L, parallel::detectCores())
  skip_if(nWorkers < 2L, "needs 2 cores")

  dir <- file.path(tmpdir, "shared")
  checkPath(dir, create = TRUE)
  nEach <- 40L
  for (w in seq_len(nWorkers)) for (i in seq_len(nEach))
    writeLines(paste(w, i), file.path(dir, sprintf("w%d_%03d.txt", w, i)))

  cl <- parallel::makeCluster(nWorkers)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterApply(cl, seq_len(nWorkers), function(w, dir, nEach) {
    suppressWarnings(require("reproducible", quietly = TRUE))
    for (i in seq_len(nEach))
      reproducible:::appendChecksumsTable(file.path(dir, "CHECKSUMS.txt"), sprintf("w%d_%03d.txt", w, i),
                                          destinationPath = dir, verbose = -2)
    TRUE
  }, dir = dir, nEach = nEach)

  cs <- utils::read.table(file.path(dir, "CHECKSUMS.txt"), header = TRUE, stringsAsFactors = FALSE)
  expect_setequal(cs$file, sprintf("w%d_%03d.txt", rep(seq_len(nWorkers), each = nEach), seq_len(nEach)))
  ## the lock file is hidden, so Checksums() does not list it among the folder's files
  expect_false(any(grepl("lock", list.files(dir))))
})
