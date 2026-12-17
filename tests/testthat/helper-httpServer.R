## A minimal HTTP/1.1 server in a separate R process, base R only (serverSocket()), for download
## tests that need what a real server does and a file:// url cannot: a Content-Length, an ETag,
## and a connection that drops part-way through the body.
##
## `body` is served at /<name>; everything else is a 404. The first `dropFirst` GETs send the
## headers and only a third of the body, then close the connection. Returns the base url and a
## function that stops the server.
## The first `expiredFirst` GETs are answered `transientStatus` (default `618 jwt:expired`, as
## GitHub does when a signed release-asset redirect has expired; 408 is a request timeout).
## `etag = NULL` sends no ETag. `extraHeaders` (e.g. "Content-Encoding: gzip") are added to every
## answer. The first `corruptFirst` GETs send a body of the right length with its first byte
## changed (differently each time).
## With `cutAt > 0`, every GET sends at most `cutAt` bytes of its body, waits a second (so the
## client has read them) and closes the connection, as a server that ends each transfer at a
## fixed byte count. `ranges = "honour"` advertises
## `Accept-Ranges: bytes` and answers `Range: bytes=N-` with 206 and the tail; `"ignore"`
## advertises it but answers every GET with 200 and the whole body; `"none"` does neither.
## Each request line is appended to `<dir>/requests.log` (method, path, Range header).
startTestHttpServer <- function(body, name = "file.bin", dropFirst = 0L, expiredFirst = 0L,
                                transientStatus = 618L,
                                corruptFirst = 0L, extraHeaders = character(),
                                etag = '"abc123"',
                                cutAt = 0, ranges = c("none", "honour", "ignore"),
                                dir = tempfile("httpServer")) {
  ranges <- match.arg(ranges)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  ## The paths are pasted into the server script as "..." strings: a Windows path's
  ## backslashes ("C:\\Users") are escapes there, so the script would not parse.
  dir <- normalizePath(dir, winslash = "/")
  bodyFile <- file.path(dir, "body.bin")
  portFile <- file.path(dir, "port.txt")
  writeBin(body, bodyFile)
  script <- file.path(dir, "server.R")
  writeLines(c(
    sprintf('body <- readBin("%s", "raw", file.size("%s"))', bodyFile, bodyFile),
    'ss <- NULL',
    'for (try in 1:50) {',
    '  port <- sample(20000:60000, 1)',
    '  ss <- tryCatch(serverSocket(port), error = function(e) NULL)',
    '  if (!is.null(ss)) break',
    '}',
    sprintf('writeLines(as.character(port), "%s.tmp"); file.rename("%s.tmp", "%s")',
            portFile, portFile, portFile),
    'gets <- 0L; reqs <- 0L',
    'repeat {',
    '  con <- socketAccept(ss, blocking = TRUE, open = "r+b", timeout = 300)',
    '  req <- character()',
    '  repeat {',
    '    l <- readLines(con, n = 1)',
    '    if (!length(l) || !nzchar(sub("\\r$", "", l))) break',
    '    req <- c(req, l)',
    '  }',
    '  if (!length(req)) { close(con); next }',
    '  parts <- strsplit(req[1], " ")[[1]]',
    '  if (identical(parts[2], "/quit")) { close(con); break }',
    sprintf('  if (!identical(parts[2], "/%s")) {', name),
    '    writeBin(charToRaw("HTTP/1.1 404 Not Found\\r\\nContent-Length: 0\\r\\nConnection: close\\r\\n\\r\\n"), con)',
    '    close(con); next',
    '  }',
    '  if (identical(parts[1], "GET")) {',
    '    reqs <- reqs + 1L',
    sprintf('    if (reqs <= %dL) {', as.integer(expiredFirst)),
    sprintf(paste0('      writeBin(charToRaw("HTTP/1.1 %d Transient\\r\\nContent-Length: 0\\r\\n',
                   'Connection: close\\r\\n\\r\\n"), con)'),
            as.integer(transientStatus)),
    '      close(con); next',
    '    }',
    '  }',
    '  rng <- sub("\\r$", "", grep("^range:", req, ignore.case = TRUE, value = TRUE))',
    paste0('  cat(parts[1], parts[2], if (length(rng)) rng[1] else "", "\\n", file = "',
           file.path(dir, "requests.log"), '", append = TRUE)'),
    '  from <- 0',
    sprintf('  if (identical("%s", "honour") && length(rng))', ranges),
    '    from <- as.numeric(sub("^range:\\\\s*bytes=([0-9]+)-.*$", "\\\\1", rng[1], ignore.case = TRUE))',
    '  slice <- if (from > 0) body[-seq_len(from)] else body',
    '  hdr <- paste0(if (from > 0) "HTTP/1.1 206 Partial Content\\r\\n" else "HTTP/1.1 200 OK\\r\\n",',
    '                "Content-Type: application/octet-stream\\r\\n",',
    sprintf('                if (identical("%s", "none")) "" else "Accept-Ranges: bytes\\r\\n",', ranges),
    '                if (from > 0) paste0("Content-Range: bytes ", format(from, scientific = FALSE), "-",',
    '                                     length(body) - 1, "/", length(body), "\\r\\n"),',
    '                "Content-Length: ", length(slice), "\\r\\n",',
    sprintf('                "%s%sConnection: close\\r\\n\\r\\n")',
            if (length(extraHeaders)) paste0(extraHeaders, "\\r\\n", collapse = "") else "",
            if (is.null(etag)) "" else paste0("ETag: ", gsub('"', '\\\\"', etag), "\\r\\n")),
    '  writeBin(charToRaw(hdr), con)',
    '  if (identical(parts[1], "GET")) {',
    '    gets <- gets + 1L',
    sprintf('    if (gets <= %dL) slice <- slice[seq_len(length(body) %%/%% 3)]', as.integer(dropFirst)),
    sprintf('    if (gets <= %dL) slice[1] <- as.raw(bitwXor(as.integer(slice[1]), gets))',
            as.integer(corruptFirst)),
    sprintf('    cut <- %s > 0 && length(slice) > %s', format(cutAt, scientific = FALSE),
            format(cutAt, scientific = FALSE)),
    sprintf('    if (cut) slice <- slice[seq_len(%s)]', format(cutAt, scientific = FALSE)),
    '    writeBin(slice, con)',
    ## let the client read what was sent before the connection closes, as over a real network
    '    if (cut) { flush(con); Sys.sleep(1) }',
    '  }',
    '  flush(con); close(con)',
    '}'
  ), script)
  system2(file.path(R.home("bin"), "Rscript"), shQuote(script),
          stdout = file.path(dir, "server.log"), stderr = file.path(dir, "server.log"), wait = FALSE)
  deadline <- Sys.time() + 30
  while (!file.exists(portFile) && Sys.time() < deadline) Sys.sleep(0.1)
  if (!file.exists(portFile))
    testthat::skip(paste("test HTTP server did not start:",
                         paste(tryCatch(readLines(file.path(dir, "server.log"), warn = FALSE),
                                        error = function(e) ""), collapse = " ")))
  base <- paste0("http://127.0.0.1:", readLines(portFile))
  list(url = paste0(base, "/", name), requests = file.path(dir, "requests.log"),
       stop = function() try(suppressWarnings(readLines(paste0(base, "/quit"))), silent = TRUE))
}
