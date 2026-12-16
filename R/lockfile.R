## Vendored from r-lib/filelock (MIT, (c) filelock authors; see inst/COPYRIGHTS), PredictiveEcology fork
## 1.0.3.9002: CRAN filelock 1.0.3 leaks one file descriptor each time lock() fails (r-lib/filelock#58),
## and its unlock() cannot delete the lock file. The C code is in src/. Remove src/ and this file and go
## back to importing filelock (>= the first CRAN release with #58 and `unlock(remove =)`) when there is one.
##
## Advisory file lock on `path` (fcntl on Unix, LockFileEx on Windows), created if absent.
##   .lockFile(path, exclusive = TRUE, timeout = Inf): `timeout` in ms (0 = do not wait); returns a lock
##     object, or NULL if the timeout passed. A lock already held by this process is counted, not waited on.
##   .unlockFile(lock, remove = FALSE): releases it; `remove = TRUE` deletes the file of an exclusive lock
##     first (not on Windows). A waiter that finds its file replaced starts over on the new one.
## Use only these two on a path: a lock taken through another library on the same file in this process
## does not conflict with these, and closing either one releases both.
##
#' @useDynLib reproducible, .registration = TRUE, .fixes = "c_"
NULL

is_string <- function(x) is.character(x) && length(x) == 1 && !is.na(x)
is_flag <- function(x) is.logical(x) && length(x) == 1 && !is.na(x)
is_timeout <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 0

.lockFile <- function(path, exclusive = TRUE, timeout = Inf) {
  stopifnot(is_string(path))
  stopifnot(is_flag(exclusive))
  stopifnot(is_timeout(timeout))

  ## Inf if encoded as -1 in our C code
  if (timeout == Inf) {
    timeout <- -1L
  }

  dn <- dirname(path)
  ndn <- normalizePath(dn)
  if (!file.exists(ndn)) {
    stop("Directory of lock file does not exist: `", dn, "`.")
  }
  path <- file.path(ndn, basename(path))

  res <- .Call(c_reproducible_lock, enc2utf8(path), exclusive, as.integer(timeout))

  if (is.null(res)) res else structure(res, class = "reproducible_lock")
}

.unlockFile <- function(lock, remove = FALSE) {
  if (!inherits(lock, "reproducible_lock")) {
    stop("`.unlockFile()` needs a lock object, not a file name")
  }
  stopifnot(is_flag(remove))
  .Call(c_reproducible_unlock, lock, remove)
}

#' @export
print.reproducible_lock <- function(x, ...) {
  unlocked <- .Call(c_reproducible_is_unlocked, x)
  cat(
    if (unlocked) "Unlocked lock on " else "Lock on ",
    sQuote(x[[2]]),
    "\n",
    sep = ""
  )
  invisible(x)
}
