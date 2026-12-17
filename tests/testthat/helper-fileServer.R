## A local HTTP server for download tests that need several files under one url, which
## startTestHttpServer() (one body, one name) cannot give: a directory of files served the way
## S3 serves them, with each file's MD5 as its ETag, HEAD answered as GET without the body, a 404
## for a name that is not there, and an HTML index for a path ending in "/".
##
## `dir` is the document root. Returns the base url (no trailing slash), the request log (one
## "METHOD /path" line per request) and a function that stops the server. Skips the test when
## httpuv is not installed.
##
## The server is an Rscript started with system2(wait = FALSE), not callr::r_bg(): once processx
## has started a child, its SIGCHLD handler replaces the one parallel installed, and the detached
## showCache pre-warm forks that later tests count are no longer reaped (they stay as zombies).
startFileServer <- function(dir) {
  testthat::skip_if_not_installed("httpuv")
  ## The paths are pasted into the server script as "..." strings: a Windows path's backslashes
  ## ("C:\\Users") are escapes there, so the script would not parse.
  dir <- normalizePath(dir, winslash = "/")
  work <- tempfile("fileServer")
  dir.create(work)
  work <- normalizePath(work, winslash = "/")
  log <- file.path(work, "requests.log")
  pidFile <- file.path(work, "pid.txt")
  file.create(log)
  port <- httpuv::randomPort()
  script <- file.path(work, "server.R")
  writeLines(c(
    sprintf('dir <- "%s"; log <- "%s"', dir, log),
    sprintf('writeLines(as.character(Sys.getpid()), "%s")', pidFile),
    sprintf('httpuv::runServer("127.0.0.1", %d, list(call = function(req) {', port),
    '  path <- utils::URLdecode(req$PATH_INFO)',
    '  cat(req$REQUEST_METHOD, path, "\\n", file = log, append = TRUE)',
    '  f <- file.path(dir, sub("^/", "", path))',
    '  head <- req$REQUEST_METHOD == "HEAD"',
    '  if (identical(path, "/__up"))',
    '    return(list(status = 200L, headers = list(Connection = "close"), body = "up"))',
    '  if (dir.exists(f)) {',
    '    html <- paste0("<html><body>",',
    '                   paste0("<a href=\\"", list.files(f), "\\">", list.files(f), "</a>", collapse = "\\n"),',
    '                   "</body></html>")',
    '    return(list(status = 200L, headers = list("Content-Type" = "text/html", Connection = "close"),',
    '                body = if (head) "" else html))',
    '  }',
    '  if (!file.exists(f)) return(list(status = 404L, headers = list(Connection = "close"), body = ""))',
    '  list(status = 200L, headers = list(',
    '    "Content-Type" = "application/octet-stream", "Content-Encoding" = "identity",',
    '    "Content-Length" = as.character(file.size(f)), Connection = "close",',
    '    ETag = paste0("\\"", unname(tools::md5sum(f)), "\\"")',
    '  ), body = if (head) "" else readBin(f, "raw", file.size(f)))',
    '}))'
  ), script)
  system2(file.path(R.home("bin"), "Rscript"), shQuote(script),
          stdout = file.path(work, "server.log"), stderr = file.path(work, "server.log"),
          wait = FALSE)
  url <- paste0("http://127.0.0.1:", port)
  up <- FALSE
  for (i in 1:100) {
    up <- tryCatch(identical(readLines(paste0(url, "/__up"), warn = FALSE), "up"),
                   error = function(e) FALSE, warning = function(w) FALSE)
    if (up) break
    Sys.sleep(0.1)
  }
  stopServer <- function() {
    if (file.exists(pidFile)) tools::pskill(as.integer(readLines(pidFile, warn = FALSE)))
  }
  if (!up) {
    stopServer()
    testthat::skip(paste("test file server did not start:",
                         paste(tryCatch(readLines(file.path(work, "server.log"), warn = FALSE),
                                        error = function(e) ""), collapse = " ")))
  }
  file.create(log) # the readiness request above is not a request under test
  list(url = url, log = log, stop = stopServer)
}
