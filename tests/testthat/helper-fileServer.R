## A local HTTP server for download tests that need several files under one url, which
## startTestHttpServer() (one body, one name) cannot give: a directory of files served the way
## S3 serves them, with each file's MD5 as its ETag, HEAD answered as GET without the body, a 404
## for a name that is not there, and an HTML index for a path ending in "/".
##
## `dir` is the document root. Returns the base url (no trailing slash), the request log (one
## "METHOD /path" line per request) and a function that stops the server. Skips the test when
## httpuv or callr is not installed.
startFileServer <- function(dir) {
  testthat::skip_if_not_installed("httpuv")
  testthat::skip_if_not_installed("callr")
  log <- tempfile("fileServerLog")
  file.create(log)
  port <- httpuv::randomPort()
  bg <- callr::r_bg(function(dir, log, port) {
    httpuv::runServer("127.0.0.1", port, list(call = function(req) {
      path <- utils::URLdecode(req$PATH_INFO)
      cat(req$REQUEST_METHOD, path, "\n", file = log, append = TRUE)
      f <- file.path(dir, sub("^/", "", path))
      head <- req$REQUEST_METHOD == "HEAD"
      if (identical(path, "/__up")) return(list(status = 200L, headers = list(Connection = "close"), body = "up"))
      if (dir.exists(f)) {
        html <- paste0("<html><body>",
                       paste0('<a href="', list.files(f), '">', list.files(f), "</a>", collapse = "\n"),
                       "</body></html>")
        return(list(status = 200L, headers = list("Content-Type" = "text/html", Connection = "close"),
                    body = if (head) "" else html))
      }
      if (!file.exists(f)) return(list(status = 404L, headers = list(Connection = "close"), body = ""))
      list(status = 200L, headers = list(
        "Content-Type" = "application/octet-stream", "Content-Encoding" = "identity",
        "Content-Length" = as.character(file.size(f)), Connection = "close",
        ETag = paste0('"', unname(tools::md5sum(f)), '"')
      ), body = if (head) "" else readBin(f, "raw", file.size(f)))
    }))
  }, list(dir = dir, log = log, port = port))
  url <- paste0("http://127.0.0.1:", port)
  for (i in 1:100) {
    up <- tryCatch(identical(readLines(paste0(url, "/__up"), warn = FALSE), "up"),
                   error = function(e) FALSE, warning = function(w) FALSE)
    if (up) break
    Sys.sleep(0.1)
  }
  if (!up) {
    bg$kill()
    testthat::skip("test file server did not start")
  }
  file.create(log) # the readiness request above is not a request under test
  list(url = url, log = log, stop = function() bg$kill())
}
