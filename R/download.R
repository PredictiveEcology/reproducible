utils::globalVariables(c(
  "goe", "goc", "gauth_path"
))

#' A wrapper around a set of downloading functions
#'
#' Currently, this only deals with `googledrive::drive_download`,
#' and [utils::download.file()]. In general, this is not intended for use by a
#' user.
#'
#' @inheritParams prepInputs
#' @inheritParams preProcess
#' @inheritParams prepInputs
#' @inheritParams extractFromArchive
#' @param overwrite Passed on to `googledrive::drive_download()`, which writes into a
#'   temporary directory; it does not decide what is downloaded. See [preProcess()].
#' @param dlFun Optional "download function" name, such as `"raster::getData"`, which does
#'              custom downloading, in addition to loading into R. Still experimental.
#'              In a quoted `dlFun`, `targetFile` and `destinationPath` are the values
#'              `prepInputs()` is using (`destinationPath` is the shared folder when
#'              `reproducible.destinationPathShared` is set), the `...` values are visible,
#'              and other names resolve from the calling environment.
#' @param ... Passed to `dlFun`. Still experimental. Can be e.g., `type` for google docs.
#' @param checksumFile A character string indicating the absolute path to the `CHECKSUMS.txt`
#'                     file.
#' @inheritParams loadFromCache
#' @inheritParams Cache
#' @author Eliot McIntire
#' @return
#' This function is called for its side effects, which will be a downloaded file
#' (`targetFile`), placed in `destinationPath`. This file will be checksummed, and
#' that checksum will be appended to the `checksumFile`.
#'
#' @keywords internal
#' @include checksums.R
downloadFile <- function(archive, targetFile, neededFiles,
                         destinationPath = getOption("reproducible.destinationPath", "."), quick,
                         checksumFile, dlFun = NULL,
                         checkSums, url, needChecksums, preDigest,
                         overwrite = getOption("reproducible.overwrite", TRUE),
                         alsoExtract = "similar",
                         verbose = getOption("reproducible.verbose", 1),
                         purge = FALSE, .tempPath, .callingEnv,
                         ...) {
  dots <- list(...)
  # if (is.null(dots$.callingEnv)) {
  #   .callingEnv <- parent.frame()
  # } else {
  #   .callingEnv <- dots$.callingEnv
  #   dots$.callingEnv <- NULL
  # }

  # browser(expr = exists("._downloadFile_1"))
  if (missing(.tempPath)) {
    .tempPath <- .downloadStagingDir(destinationPath)
    on.exit(unlink(.tempPath, recursive = TRUE), add = TRUE)
  }
  if (missing(targetFile)) {
    targetFile <- NULL
  }

  if (!is.null(url) || !is.null(dlFun)) {
    missingNeededFiles <- missingFiles(neededFiles, checkSums, destinationPath)

    if (missingNeededFiles) { # needed may be missing, but maybe can skip download b/c archive exists
      if (!is.null(archive)) {
        localArchivesExist <- file.exists(archive)
        if (any(localArchivesExist)) {
          filesInLocalArchives <- unique(unlist(lapply(archive, .listFilesInArchive)))
          neededFilesRel <- makeRelative(neededFiles, destinationPath)
          haveAll <- if (isNULLorNA(neededFiles) || length(neededFiles) == 0) FALSE else all(neededFilesRel %in% filesInLocalArchives)
          if (haveAll) { # local archive has all files needed
            extractedFromArchive <- extractFromArchive(
              archive = archive[localArchivesExist],
              destinationPath = destinationPath,
              neededFiles = neededFiles, checkSums = checkSums,
              needChecksums = needChecksums,
              checkSumFilePath = checksumFile,
              quick = quick,
              .tempPath = .tempPath
            )
            checkSums <- if (!file.exists(checksumFile) || is.null(neededFiles) || length(neededFiles) == 0) {
              needChecksums <- 1
              .emptyChecksumsResult
            } else {
              Checksums(
                files = neededFiles,
                checksumFile = checksumFile,
                path = destinationPath,
                quickCheck = quick,
                write = FALSE,
                verbose = verbose
              )
            }

            # Check again, post extract ... If FALSE now, then it got it from local, already existing archive
            missingNeededFiles <- missingFiles(neededFiles, checkSums, destinationPath)
            if (!missingNeededFiles) {
              archive <- archive[localArchivesExist]
            }
          } else {
            messagePreProcess("Have local archive, ", archive, ", but its files are not listed in the CHECKSUMS.txt file.", verbose = verbose)
            messagePreProcess("\nRedownloading to start from file at url...", verbose = verbose)
          }
        }
      }
    }

    if (missingNeededFiles) {
      if (needChecksums == 0) needChecksums <- 2 # use binary addition -- 1 is new file, 2 is append
      ## Say which local copies failed their checksum: they are about to be replaced.
      bad <- checkSums$expectedFile[checkSums$result %in% "FAIL"]
      bad <- bad[file.exists(makeAbsolute(bad, destinationPath))]
      if (length(bad)) {
        badPaths <- unique(normPath(c(makeAbsolute(bad, destinationPath), .sharedCopiesOf(bad, archive, destinationPath, url))))
        messagePreProcess("Local cop", if (length(badPaths) > 1) "ies do" else "y does",
                          " not match CHECKSUMS.txt; downloading again to replace:\n  ",
                          paste(badPaths, collapse = "\n  "), verbose = verbose)
      }
    }

    if (missingNeededFiles) {
      fileToDownload <- if (is.null(archive[1])) {
        neededFiles
      } else {
        result <- checkSums[checkSums$expectedFile %in% basename(archive[1]), ]$result
        missingArchive <- !isTRUE(result == "OK")
        if (missingArchive) {
          archive[1]
        } else {
          NA # means nothing to download because the archive is already in hand
        }
      }

      # The download step
      failed <- 1
      numTries <- 2

      while (failed > 0 && failed <= numTries) {
        messOrig <- character()
        warns <- character()
        withCallingHandlers({
          downloadResults <- tryCatch(
            downloadRemote(
              url = url,
              archive = archive, # both url and fileToDownload must be NULL to skip downloading
              targetFile = targetFile,
              fileToDownload = fileToDownload,
              messSkipDownload = .message$SkipDownload,
              checkSums = checkSums,
              dlFun = dlFun,
              destinationPath = destinationPath,
              overwrite = overwrite,
              purge = purge,
              needChecksums = needChecksums,
              preDigest = preDigest,
              alsoExtract = alsoExtract,
              verbose = verbose,
              .tempPath = .tempPath,
              .callingEnv = .callingEnv,
              ...
            )
            , error = function(e) {
              .downloadErrorFn(e)
            }

          )
        },
        warning = function(w) {
          warns <<- w$message
        },
        message = function(m) {
          messOrig <<- c(messOrig, m$message)
        })
        if (isTRUE(isDirectory(url, mustExist = FALSE, probe = TRUE)) && !is(downloadResults, "try-error")) {
          fileToDownload <- downloadResults$destFile
          neededFiles <- downloadResults$destFile
        }

        if (is(downloadResults, "try-error")) {
          if (any(grepl("is required but not yet installed", messOrig)))
            failed <- numTries + 2
          # retrying a browser check cannot succeed; go straight to the manual-download advice
          if (any(grepl(.txtBrowserChallenge, downloadResults, fixed = TRUE)))
            failed <- max(failed, numTries)
          # two downloads that differ will not agree on a third
          if (any(grepl(.txtHashMismatch, downloadResults, fixed = TRUE)))
            failed <- max(failed, numTries)

          downloadResults <- dlErrorHandling(failed, downloadResults, warns, messOrig, numTries, url,
                                             fileToDownload, destinationPath, targetFile, checksumFile,
                                             verbose)

          failed <- failed + 1
        } else {
          # This is so that we essentially treat it as a file, not an object, which means
          #   the second time we try this call, we can access the file locally, without needed to download
          if (is(downloadResults$out, "Spatial")) downloadResults$out <- NULL # TODO This appears to be a bug
          failed <- 0
        }
      }

      if (file.exists(checksumFile)) {
        # This is case where we didn't know what file to download, and only now
        if (is.null(fileToDownload) ||
            tryCatch(isTRUE(is.na(fileToDownload)), warning = function(x) FALSE)) {
          # do we know
          fileToDownload <- downloadResults$destFile
        }
        if (!is.null(fileToDownload)) {
          if ((length(readLines(checksumFile)) > 0)) {
            checkSums <-
              Checksums(
                files = fileToDownload,
                checksumFile = checksumFile,
                path = destinationPath,
                quickCheck = quick,
                write = FALSE,
                verbose = verbose - 1
              )
            isOK <- checkSums[checkSums$expectedFile %in% basename(fileToDownload) |
                                checkSums$actualFile %in% basename(fileToDownload), ]$result
            isOK <- isOK[!is.na(isOK)] == "OK"
            if (length(isOK) > 0) { # This is length 0 if there are no entries in the Checksums
              if (!isTRUE(all(isOK))) {
                if (purge > 0) {
                  # This is case where we didn't know what file to download, and only now
                  # do we know
                  checkSums <- .purge(
                    checkSums = checkSums,
                    purge = purge,
                    url = fileToDownload
                  )
                  downloadResults$needChecksums <- 2
                } else {
                  tf <- tryCatch(
                    makeRelative(targetFile, destinationPath) %in% fileToDownload,
                    error = function(x) {
                      FALSE
                    }
                  )
                  af <- tryCatch(
                    basename2(archive) %in% fileToDownload,
                    error = function(x) {
                      FALSE
                    }
                  )

                  sc <- sys.calls()
                  piCall <- grep("^prepInputs", sc, value = TRUE)
                  purgeTry <- if (length(piCall)) {
                    gsub(piCall,
                         pattern = ")$",
                         replacement = paste0(", purge = 7)")
                    )
                  } else {
                    ""
                  }
                  # CRAN policy: fail gracefully if the resource "has changed".
                  # A checksum mismatch means the remote file differs from what
                  # is expected; inside a test *on CRAN*, abort the remainder of
                  # the block via skip() rather than stop() (see dlErrorHandling()
                  # for the matching "not available" case, and for the rationale
                  # behind reading TESTTHAT/NOT_CRAN directly). Elsewhere, fall
                  # through to the informative stop() below.
                  if (identical(Sys.getenv("TESTTHAT"), "true") &&
                      !identical(Sys.getenv("NOT_CRAN"), "true")) {
                    testthat::skip(paste0("Downloaded ", url, " no longer matches its expected ",
                                          "checksum (resource changed); skipping remainder of ",
                                          "test on CRAN (policy: fail gracefully)"))
                  }
                  localCopies <- unique(normPath(c(makeAbsolute(fileToDownload, destinationPath),
                                                   .sharedCopiesOf(fileToDownload, archive, destinationPath, url))))
                  stop(
                    "\nDownloaded version of ", normPath(fileToDownload), " from url: ", url,
                    " did not match its entry in ", checksumFile, " (checksums failed).\n",
                    "Either the download was damaged, or the file at the url has changed since it ",
                    "was recorded.\n",
                    " 1) If this may be an intermittent internet problem, rerun this call.\n",
                    " 2) To download it again and record its new checksum, rerun with purge = 7",
                    if (nzchar(purgeTry[1])) paste0(":\n      ", paste(purgeTry, collapse = "")) else ".",
                    "\n    That replaces ", singularPlural(c("the local copy", "all local copies"), l = localCopies),
                    ":\n      ", paste(localCopies, collapse = "\n      "),
                    "\n 3) Or remove only this file's entry from the checksums file, then rerun this call:\n",
                    "      reproducible::purgeChecksums('", checksumFile, "', fileToRemove = '", fileToDownload, "')",
                    call. = FALSE
                  )
                }
              } else if (isTRUE(all(isOK))) {
                downloadResults$needChecksums <- 0
              }
            }
          }
        }
      } # checksum file doesn't exist
    } else {
      # not missing any files to download
      fileAlreadyDownloaded <- if (is.null(archive[1])) {
        expectedFile <- checkSums[compareNA(checkSums$result, "OK"), ]$expectedFile

        archivePossibly <- setdiff(expectedFile, neededFiles)
        archivePossibly <- .isArchive(archivePossibly)
        if (!is.null(archivePossibly)) {
          archivePossibly
        } else {
          neededFiles
        }
      } else {
        archive
      }

      downloadResults <- list(
        needChecksums = needChecksums,
        destFile = makeAbsolute(fileAlreadyDownloaded, destinationPath)
      )
      if (is.null(targetFile)) {
        messagePreProcess("Skipping download because all needed files are listed in ",
                          "CHECKSUMS.txt file and are present.",
                          " To download them again, rerun with purge = 7.",
                          verbose = verbose
        )
      } else {
        if (exists("extractedFromArchive", inherits = FALSE)) {
          messagePreProcess("Skipping download: All requested files extracted from local archive:\n    ",
                            archive,
                            verbose = verbose
          )
        } else {
          messagePreProcess("Skipping download. All requested files already present", verbose = verbose)
        }
      }
    }
    archiveReturn <- if (is.null(archive)) {
      .isArchive(downloadResults$destFile)
    } else {
      if (!file.exists(archive)) {
        if (length(.isArchive(downloadResults$destFile))) {
          hardLinkOrCopy(downloadResults$destFile, archive, verbose = verbose)
        }
      }
      archive
    }

    ## This was commented out because of LandWeb -- removed b/c of this case:
    ##  have local archive, but not yet have the targetFile
    # if (!is.null(downloadResults$destFile))
    #   neededFiles <- unique(basename(c(downloadResults$destFile, neededFiles)))
  } else {
    downloadResults <- list(needChecksums = needChecksums, destFile = NULL)
    archiveReturn <- archive
  }
  list(
    needChecksums = downloadResults$needChecksums, archive = archiveReturn,
    neededFiles = neededFiles,
    downloaded = downloadResults$destFile, checkSums = checkSums, object = downloadResults$out
  )
}

#' Download file from Google Drive
#'
#' @param url  The url (link) to the file.
#'
#' @author Eliot McIntire and Alex Chubaty
#' @keywords internal
#' @inheritParams preProcess
#' @param ... Not used here. Only used to allow other arguments to other fns to not fail.
#'
dlGoogle <- function(url, archive = NULL, targetFile = NULL,
                     checkSums, messSkipDownload, destinationPath, type = NULL,
                     overwrite, needChecksums, verbose = getOption("reproducible.verbose", 1),
                     team_drive = NULL, ...) {
  .requireNamespace("googledrive", stopOnFALSE = TRUE)

  if (missing(destinationPath)) {
    destinationPath <- tempdir2(rndstr(1, 6))
  }
  downloadFilename <- assessGoogle(
    url = url, archive = archive,
    targetFile = targetFile,
    destinationPath = destinationPath,
    verbose = verbose,
    team_drive = team_drive
  )

  destFile <- file.path(destinationPath, basename2(downloadFilename))

  # Feature B: now that the Drive filename is resolved, consult the user remap
  # hook. If it returns an alternative (public HTTPS) URL, fetch that via the
  # generic path instead -- this bypasses Google Drive auth entirely (intended,
  # for public mirrors such as Arbutus) and lets the parallel ranged-download
  # path apply. `targetFile` keeps the on-disk name equal to the Drive filename
  # so downstream checksum/extract logic is unchanged.
  remapUrl <- .applyUrlRemap(url, basename2(downloadFilename), verbose = verbose)

  # No-auth bypass: fetch over plain HTTPS with no googledrive token when any of:
  #   * the user passes the public web-download form of the URL
  #     (`uc?export=download&id=` / `drive.usercontent.google.com/download`);
  #   * `options(reproducible.gdriveNoAuth = TRUE)` is set;
  #   * no Drive token is loaded -- in which case `assessGoogle()` above
  #     *already* read the metadata anonymously, which is only possible for a
  #     public ("Anyone with the link") file, so the public endpoint is
  #     guaranteed to work and authentication would only fail. This makes the
  #     common "no token, public file" case Just Work, silently.
  # A user remap (above) still takes precedence.
  publicNoAuth <- identical(remapUrl, url) &&
    (isGoogleDownloadURL(url) || isTRUE(getOption("reproducible.gdriveNoAuth", FALSE)) ||
       !.gdriveHasToken())

  if (!isTRUE(checkSums[checkSums$expectedFile == basename(destFile), ]$result == "OK")) {
    if (!identical(remapUrl, url)) {
      res <- dlGeneric(
        url = remapUrl, destinationPath = destinationPath,
        targetFile = basename2(downloadFilename), applyRemap = FALSE, verbose = verbose
      )
      return(list(destFile = res$destFile, needChecksums = needChecksums))
    }
    if (isTRUE(publicNoAuth)) {
      res <- .dlGooglePublic(
        url = url, destinationPath = destinationPath,
        targetFile = basename2(downloadFilename), verbose = verbose
      )
      return(list(destFile = res$destFile, needChecksums = needChecksums))
    }
    messagePreProcess("Downloading from Google Drive.", verbose = verbose)
    fs <- attr(archive, "fileSize")
    if (is.null(fs)) {
      fs <- attr(downloadFilename, "fileSize")
      if (is.null(fs)) {
        fs <- attr(assessGoogle(url, verbose = verbose, team_drive = team_drive), "fileSize")
      }
    }
    if (!is.null(fs)) {
      if (!is.numeric(fs))
        fs <- as.numeric(fs)
      class(fs) <- "object_size"
    }
    isLargeFile <- ifelse(is.null(fs), FALSE, fs > 1e6)

    # download_with_speed(url, local_path = destFile)
    if (.requireNamespace("httr2", stopOnFALSE = FALSE)) {
      downloadCall <-
        quote(
          download_resumable_httr2(
            url, local_path = destFile,
            gdriveDetails = list(id = googledrive::as_id(url),
                                 drive_resource = attr(downloadFilename, "drive_resource"))))
      # downloadCall <- quote(drive_downloadWProgress(url, local_path = destFile))
    } else {
      downloadCall <- quote(
        googledrive::drive_download(
          googledrive::as_id(url),
          path = destFile,
          type = type,
          overwrite = overwrite)
      )
    }

    useGoogleDrive <- TRUE
    if (isTRUE(getOption("reproducible.useGdown", FALSE))) {
      messForGdownIsTRUE <- "options('reproducible.useGdown') is TRUE"
      gdown <- "gdown"
      if (nchar(Sys.which(gdown))) {
        gdownCall <- paste0(gdown, " ", googledrive::as_id(url), " -O '", destFile, "'")
        messagePreProcess("Using gdown to get files from GoogleDrive because ", messForGdownIsTRUE)

        b <- try(system(gdownCall))
        if (!is(b, "try-error")) {# likely because of authentication
          messagePreProcess(messForGdownIsTRUE, ", but the attempt failed; possibly a private url?\n",
                            url, "\nUsing googledrive package")
          useGoogleDrive <- FALSE
        }
      } else {
        messagePreProcess(messForGdownIsTRUE,
                          ", but gdown is not available at the cmd line; skipping")
      }
    }

    if (isTRUE(useGoogleDrive)) {
      a <- tryCatch(
        retry(downloadCall, retries = 2),
        error = function(e) {
          # Reactive no-auth fallback: the authenticated download failed (e.g.
          # an expired/absent token). If the file is in fact public, fetch it
          # silently via the no-auth endpoint and carry on; only if that *also*
          # fails do we surface the original authentication error.
          pub <- tryCatch(
            .dlGooglePublic(url = url, destinationPath = destinationPath,
                            targetFile = basename2(downloadFilename), verbose = 0),
            error = function(e2) NULL)
          if (is.null(pub)) stop(e)
          messagePreProcess("Downloaded public Google Drive file without authentication.",
                            verbose = verbose)
          pub
        })
    }
  } else {
    messagePreProcess(messSkipDownload, verbose = verbose)
    needChecksums <- 0
  }

  return(list(destFile = destFile, needChecksums = needChecksums))
}

#' Download a *public* Google Drive file without authentication
#'
#' Internal. Used by [dlGoogle()] when the user supplies the public web-download
#' form of a Drive URL (or sets `reproducible.gdriveNoAuth = TRUE`). It fetches
#' the file over plain HTTPS via [dlGeneric()] -- no googledrive token required.
#'
#' Small files stream directly. Large files (>~100 MB, or any that trip Drive's
#' "can't scan for viruses" check) first return an HTML interstitial carrying a
#' one-time `confirm` token and `uuid`; these are parsed out and the request is
#' resubmitted to `drive.usercontent.google.com/download`. If the second attempt
#' still returns HTML, the file is almost certainly not shared "Anyone with the
#' link" and we error rather than silently save the page.
#'
#' @param url The original Google Drive URL (any form).
#' @param destinationPath Directory to download into.
#' @param targetFile The resolved Drive filename (so the on-disk name and
#'   checksum bookkeeping match the authenticated path).
#' @param verbose Numeric verbosity level.
#' @return A list with `destFile`.
#' @keywords internal
#' @rdname dot-dlGooglePublic
.dlGooglePublic <- function(url, destinationPath, targetFile,
                            verbose = getOption("reproducible.verbose", 1)) {
  id <- .googleDriveId(url)
  messagePreProcess("Public Google Drive file; downloading without authentication (id: ",
                    id, ").", verbose = verbose)
  pubUrl <- paste0("https://drive.usercontent.google.com/download?id=", id,
                   "&export=download&confirm=t")
  res <- dlGeneric(url = pubUrl, destinationPath = destinationPath,
                   targetFile = targetFile, applyRemap = FALSE, verbose = verbose)

  if (.looksLikeGoogleInterstitial(res$destFile)) {
    params <- .parseGoogleConfirm(res$destFile)
    if (length(params)) {
      pubUrl2 <- paste0("https://drive.usercontent.google.com/download?",
                        paste(names(params),
                              vapply(params, utils::URLencode, character(1), reserved = TRUE),
                              sep = "=", collapse = "&"))
      res <- dlGeneric(url = pubUrl2, destinationPath = destinationPath,
                       targetFile = targetFile, applyRemap = FALSE, verbose = verbose)
    }
    if (.looksLikeGoogleInterstitial(res$destFile)) {
      unlink(res$destFile)
      stop("Public Google Drive download returned an HTML page, not the file. ",
           "Confirm the file is shared as 'Anyone with the link'. URL: ", url)
    }
  }
  res
}

# Is a googledrive OAuth token currently loaded? Returns FALSE (never prompts /
# never errors) when googledrive is absent or no token has been acquired. A
# FALSE result at the download step means `assessGoogle()`'s metadata read
# succeeded anonymously, i.e. the file is public.
.gdriveHasToken <- function() {
  if (!requireNamespace("googledrive", quietly = TRUE)) return(FALSE)
  isTRUE(tryCatch(googledrive::drive_has_token(), error = function(e) FALSE))
}

# Can the googledrive identity currently loaded actually READ `url`? A silent,
# never-prompting `drive_get()` probe: TRUE iff the metadata read succeeds, so an
# identity is only accepted when it genuinely grants access to *this* resource
# (not merely "a token loaded"). `team_drive` is forwarded for shared-drive files.
.gdriveProbe <- function(url, team_drive = NULL) {
  isTRUE(.gdriveProbeCond(url, team_drive = team_drive))
}

# Same probe, but hand back the error condition instead of FALSE, so the cascade
# can tell a definitive denial from a transient failure and can say why an
# identity was abandoned.
.gdriveProbeCond <- function(url, team_drive = NULL) {
  tryCatch({
    args <- list(googledrive::as_id(url))
    if (!is.null(team_drive))
      args[[if (utils::packageVersion("googledrive") < "2.0.0")
        "team_drive" else "shared_drive"]] <- team_drive
    suppressMessages(do.call(googledrive::drive_get, args))
    TRUE
  }, error = function(e) e)
}

# Is this error a 403 that Google documents as retriable with backoff: the per-user or
# per-project request quota (reason `userRateLimitExceeded` / `rateLimitExceeded`, "User rate
# limit exceeded"), which many workers writing to Drive at once hit? It is not a denial.
.gdriveIsRateLimit <- function(e) {
  isTRUE(grepl("rateLimitExceeded|rate limit exceeded", conditionMessage(e), ignore.case = TRUE))
}

# Is this error a definitive "this identity cannot see the file" (HTTP 403/404),
# as opposed to a transient failure -- token refresh against oauth2.googleapis.com,
# DNS, a timeout, a 5xx, a 403 rate limit -- that is worth retrying before giving the identity up?
.gdriveIsDenial <- function(e) {
  if (.gdriveIsRateLimit(e)) return(FALSE)
  msg <- conditionMessage(e)
  isTRUE(grepl("\\((403|404)\\)|\\b40[34]\\b|File not found|insufficient", msg, ignore.case = TRUE))
}

# Did gargle find no usable token for this identity ("Can't get Google credentials")?
# Not a denial and not transient: the identity is simply not available here.
.gdriveIsNoCredentials <- function(e) {
  isTRUE(grepl("can.t get google credentials", conditionMessage(e), ignore.case = TRUE))
}

# Is this error a transient Drive/network failure -- a timeout, DNS, a reset or refused
# connection, an HTTP 5xx or 429, a 403 rate limit, a token refresh against
# oauth2.googleapis.com -- that is worth running again? A denial (403/404) never is.
.gdriveIsTransient <- function(e) {
  if (.gdriveIsRateLimit(e)) return(TRUE)
  if (.gdriveIsDenial(e)) return(FALSE)
  msg <- conditionMessage(e)
  if (inherits(e, "error") && !is.null(e$parent)) msg <- paste(msg, conditionMessage(e$parent))
  isTRUE(grepl(paste0("time(d)? ?out|timeout|resolve host|could not resolve|name resolution|",
                      "connection (reset|refused|closed)|recv failure|ssl|reset by peer|",
                      "\\(5[0-9]{2}\\)|\\b5[0-9]{2}\\b|\\b429\\b|oauth2[.]googleapis[.]com|",
                      "temporarily unavailable|HTTP request"),
               msg, ignore.case = TRUE))
}

# How many times a googledrive call is re-run after a transient failure (also the number of
# retries of a configured identity in .gdrivePrepareAuth()), and the wait before the next one:
# doubling from 2 s and capped at 32 s (Google's backoff guidance; a per-user rate limit is a
# quota over a 100 s window, which the default 6 retries, 94 s in all, reach past).
.gdriveRetries <- function() getOption("reproducible.gdriveAuthRetries", 6L)
.gdriveRetryDelay <- function(attempt) as.integer(min(2^attempt, 32))
.gdriveRetryWait <- function(attempt) Sys.sleep(.gdriveRetryDelay(attempt))

# Run a googledrive call, and run it again after a transient failure (see .gdriveIsTransient())
# up to `retries` more times, waiting .gdriveRetryDelay() between them. A denial and any other error
# are raised at once, so callers keep their own handling of "File not found". `retries = 0`
# runs the call once. Wrap the call itself: .gdriveRetry(googledrive::drive_ls(...)).
.gdriveRetry <- function(expr, retries = .gdriveRetries(),
                         verbose = getOption("reproducible.verbose", 1)) {
  exprSub <- substitute(expr)
  envir <- parent.frame()
  attempt <- 0L
  repeat {
    res <- tryCatch(list(value = eval(exprSub, envir)), error = function(e) e)
    if (!inherits(res, "error")) return(res$value)
    if (attempt >= retries || !.gdriveIsTransient(res)) stop(res)
    attempt <- attempt + 1L
    messagePreProcess("Google Drive: transient failure (", substr(conditionMessage(res), 1L, 80L),
                      "); retrying in ", .gdriveRetryDelay(attempt), " s (", attempt, " of ", retries, ")",
                      verbose = verbose)
    .gdriveRetryWait(attempt)
  }
}

# The metadata of a Drive file (drive_get()) or the listing of a Drive folder (drive_ls(), with
# `ls = TRUE`). Drive is asked every time it can be reached -- the md5Checksum in the answer is
# what tells a changed remote file -- and the answer is kept, keyed on the id (and shared_drive),
# so that when Drive cannot be reached the answer last seen online is returned; see .remoteMetadata().
.gdriveMetadata <- function(id, shared_drive = NULL, ls = FALSE, cachePath = NULL,
                            verbose = getOption("reproducible.verbose", 1)) {
  id <- as.character(googledrive::as_id(id)) # a URL and its id share the saved answer
  .remoteMetadata(function() .gdriveMetadataOnline(id, shared_drive, ls),
                  .gdriveMetadataSaved, id, shared_drive, ls, identity = .gdriveMetadataIdentity,
                  what = "Google Drive", label = id, cachePath = cachePath, verbose = verbose)
}

# Ask a remote for metadata and keep the answer so the lookup still works with no internet (a
# compute node). `ask` is a function of no arguments that asks the remote; what it returns is
# saved to the cache, so it must be plain values, not a connection or response object. `store` is
# the function the answer is saved under (one per remote, e.g. .gdriveMetadataSaved()) and `...`
# its key arguments; Cache() keys on the store and `...`, so neither may change without losing
# the answers already saved. The remote is asked every time it can be reached and its fresh answer
# is returned; the saved answer is replaced only when `identity(answer)` differs from
# `identity(saved)`. `identity` keeps the fields that identify the remote content and drops the
# ones that change with every request, so an unchanged remote costs one cache read, not a clear, a
# save and the entry's lock (which parallel jobs queue behind). When the remote cannot be reached
# (see isConnectionError()) the saved answer is returned, with a message naming `what` (the remote)
# and `label` (the thing asked about). With nothing saved for the key, or an error that is not a
# connection failure, the error is raised. The answer is saved in `cachePath` (`NULL`: the
# `reproducible.cachePath` option, as for Cache()); the path is not part of the key.
.remoteMetadata <- function(ask, store, ..., identity = base::identity, what, label, cachePath = NULL,
                            verbose = getOption("reproducible.verbose", 1)) {
  storeName <- deparse(substitute(store)) # the entry's `function` tag; not part of the key
  saved <- tryCatch(
    list(value = Cache(store, ..., omitArgs = "answer", cachePath = cachePath, verbose = FALSE,
          .functionName = storeName)),
    error = function(e) NULL)
  online <- tryCatch(list(value = ask()), error = function(e) e)
  if (inherits(online, "error")) {
    if (!isConnectionError(online) || is.null(saved)) stop(online)
    messagePreProcess(what, " cannot be reached (", substr(conditionMessage(online), 1L, 80L),
                      "); using the metadata of ", label, " last seen online", verbose = verbose)
    return(saved$value)
  }
  ## Replace the saved answer only now: useCache = "overwrite" clears the entry before it runs
  ## the function, so this cannot wrap the remote call itself (a failed call would clear it).
  if (is.null(saved) || !identical(identity(saved$value), identity(online$value)))
    Cache(store, ..., answer = online$value, omitArgs = "answer",
          useCache = "overwrite", cachePath = cachePath, verbose = FALSE, .functionName = storeName)
  online$value
}

## What identifies the content of a Drive answer (a dribble from drive_get() or drive_ls()): per
## row the id, name, md5Checksum, modifiedTime and size, the fields getRemoteMetadata() uses. The
## rest (links, thumbnails, view and permission fields) can differ between two requests for the
## same file.
.gdriveMetadataIdentity <- function(answer)
  lapply(answer$drive_resource, `[`, c("id", "name", "md5Checksum", "modifiedTime", "size"))

## The store behind .gdriveMetadata(): Cache() keys on the id, shared_drive and ls (`answer`, what
## Drive said, is omitted from the key). Run by Cache() on a miss: with an answer, to save it;
## without one, so that a lookup offline with nothing saved fails rather than saves NULL.
## Its name, formals and body are part of the cache key of every answer saved since 3.2.1.9078.
.gdriveMetadataSaved <- function(id, shared_drive, ls, answer = NULL) {
  if (is.null(answer)) stop("No answer from Google Drive has been saved for ", id)
  answer
}

.gdriveMetadataOnline <- function(id, shared_drive = NULL, ls = FALSE) {
  id <- googledrive::as_id(id)
  if (isTRUE(ls)) return(.gdriveLsFolder(id, shared_drive))
  if (packageVersion("googledrive") < "2.0.0") {
    .gdriveRetry(googledrive::drive_get(id, team_drive = shared_drive))
  } else {
    .gdriveRetry(googledrive::drive_get(id, shared_drive = shared_drive))
  }
}

# What happened to the configured identities during the most recent cascade. Read
# by .stopGoogleDriveAccess(): when anonymous access then gets a 404 on a private
# file, the useful fact is *why* the authenticated attempt was abandoned, not the 404.
.gdriveLastAuth <- new.env(parent = emptyenv())

# The ordered list of auth identities to TRY for a Drive resource, each present
# only when its prerequisite exists (so we never attempt an identity that cannot
# possibly be configured). Order: a configured OAuth user email
# (`gargle_oauth_email`) first -- a user's PERSONAL Drive files are the common
# case -- then a service-account JSON named by reproducible's `GOOGLEDRIVE_AUTH`
# or gargle's `GARGLE_SERVICE_ACCOUNT`. Anonymous/public is the always-available
# final rung and is handled by the caller, not listed here.
.gdriveAuthCandidates <- function() {
  cands <- list()
  email <- getOption("gargle_oauth_email")
  if (!is.null(email) && !isFALSE(email) && any(nzchar(as.character(email))))
    cands <- c(cands, list(list(kind = "email", email = email)))
  for (ev in c("GOOGLEDRIVE_AUTH", "GARGLE_SERVICE_ACCOUNT")) {
    p <- Sys.getenv(ev, "")
    if (nzchar(p) && file.exists(path.expand(p))) {
      cands <- c(cands, list(list(kind = "service_account",
                                  path = path.expand(p), envvar = ev)))
      break
    }
  }
  cands
}

# Establish the googledrive auth state for reading `url`'s metadata, NEVER
# prompting unprompted, and report which path the read should take ("token" or
# "anon"). Rather than GUESS from gargle options ("is an email set?"), each
# candidate identity is actually TRIED and then PROBED against `url` -- it is
# accepted only if it can read this very resource -- cascading until one works:
#   0. a token already loaded (a manual `drive_auth()`) wins outright -> "token"
#      (kept as-is, no re-probe, so the cached metadata read stays fast);
#   1. `reproducible.gdriveNoAuth = TRUE` -> deauthorize, "anon" (public only);
#   2. otherwise, for each CONFIGURED identity in `.gdriveAuthCandidates()`
#      (OAuth email, then service-account JSON; absent prerequisites are skipped):
#      silently `drive_auth()` as that identity and `.gdriveProbe(url)`. The first
#      that can read the file wins -> "token". An identity that authenticates but
#      cannot see the file is deauthorized before the next is tried, so a wrong
#      (e.g. service-account) token never poisons later googledrive calls.
#   3. no configured identity worked (or none configured) -> deauthorize, "anon",
#      so the read uses an API key and never prompts; if the file is in fact
#      private the caller's own `drive_get()` then raises the pasteable-URL error.
# Trials are forced non-interactive (no OAuth browser prompt mid-cascade) and
# googledrive's own chatter is suppressed; a single "Trying ..." line per rung is
# emitted at `verbose`.
.gdrivePrepareAuth <- function(url, team_drive = NULL,
                               verbose = getOption("reproducible.verbose", 1)) {
  if (!requireNamespace("googledrive", quietly = TRUE)) return("anon")
  if (.gdriveHasToken()) return("token")
  if (isTRUE(getOption("reproducible.gdriveNoAuth", FALSE))) {
    try(googledrive::drive_deauth(), silent = TRUE)
    return("anon")
  }

  op <- options(rlang_interactive = FALSE)
  on.exit(options(op), add = TRUE)

  # A transient failure (token refresh, DNS, timeout, 5xx) must not demote a
  # configured identity to anonymous access: on a private file that ends in a
  # misleading 404. Six workers starting 20 s apart and refreshing one cached
  # token did exactly that. Retry such failures; a 403/404 denial is final.
  retries <- .gdriveRetries()
  .gdriveLastAuth$attempts <- character()
  .gdriveLastAuth$deauthed <- FALSE
  .gdriveLastAuth$restoreEmail <- NULL
  denied <- FALSE

  cands <- .gdriveAuthCandidates()
  for (cand in cands) {
    label <- if (identical(cand$kind, "email")) {
      paste0("gargle_oauth_email = '", paste(cand$email, collapse = "', '"), "'")
    } else {
      paste0("service-account JSON from $", cand$envvar)
    }
    messagePreProcess("Google Drive: trying option ", label, verbose = verbose)
    ok <- FALSE
    for (attempt in seq_len(1L + retries)) {
      res <- tryCatch({
        if (identical(cand$kind, "email")) {
          suppressMessages(googledrive::drive_auth(email = cand$email))
        } else {
          suppressMessages(googledrive::drive_auth(path = cand$path))
        }
        .gdriveProbeCond(url, team_drive = team_drive)
      }, error = function(e) e)
      if (isTRUE(res)) { ok <- TRUE; break }
      .gdriveLastAuth$attempts <- c(.gdriveLastAuth$attempts,
                                    paste0(label, ": ", conditionMessage(res)))
      if (.gdriveIsDenial(res) || .gdriveIsNoCredentials(res) || attempt > retries) break
      messagePreProcess("Google Drive: transient failure (",
                        substr(conditionMessage(res), 1L, 80L), "); retrying in ",
                        .gdriveRetryDelay(attempt), " s", verbose = verbose)
      .gdriveRetryWait(attempt)
    }
    if (ok) return("token")
    if (.gdriveIsNoCredentials(res)) {
      # gargle found no token for this identity. googledrive is still set to
      # authenticate, so the anonymous read would fail the same way: deauthorize.
      # There is no token to put back afterwards.
      denied <- TRUE
      try(googledrive::drive_deauth(), silent = TRUE)
      .gdriveLastAuth$deauthed <- TRUE
    } else if (.gdriveIsDenial(res)) {
      # This identity authenticated but cannot read the file: clear its (possibly
      # poisoning) token before trying the next rung, and remember how to put the
      # email identity back afterwards -- drive_deauth() is process-wide, and a
      # session left anonymous makes every later direct googledrive call by any
      # package see private folders as "Does not exist".
      denied <- TRUE
      if (identical(cand$kind, "email")) .gdriveLastAuth$restoreEmail <- cand$email
      try(googledrive::drive_deauth(), silent = TRUE)
      .gdriveLastAuth$deauthed <- TRUE
    }
    # A transient failure leaves the auth state alone: googledrive will try again
    # itself on the next call, and if the network is still down the caller gets
    # the real error rather than an anonymous 404.
  }

  messagePreProcess("Google Drive: trying anonymous (public) access", verbose = verbose)
  if (denied || !length(cands)) {
    if (!length(cands)) {
      # nothing configured: anonymous is the only rung, and it must not prompt
      try(googledrive::drive_deauth(), silent = TRUE)
      .gdriveLastAuth$deauthed <- TRUE
    }
  }
  "anon"
}

# Undo a denial-driven drive_deauth() once reproducible's own read is over.
# Called on exit of the caller of .gdrivePrepareAuth(). Only an OAuth email can
# be put back silently (its token is in the gargle cache); with nothing
# configured there is nothing to restore.
.gdriveRestoreAuth <- function() {
  if (!isTRUE(.gdriveLastAuth$deauthed)) return(invisible(FALSE))
  email <- .gdriveLastAuth$restoreEmail
  if (is.null(email) || !requireNamespace("googledrive", quietly = TRUE)) return(invisible(FALSE))
  op <- options(rlang_interactive = FALSE)
  on.exit(options(op), add = TRUE)
  ok <- !inherits(try(suppressMessages(googledrive::drive_auth(email = email)), silent = TRUE), "try-error")
  if (ok) .gdriveLastAuth$deauthed <- FALSE
  invisible(ok)
}

# A browser-pasteable URL for a Google Drive resource, for use in error messages.
# googledrive's own errors report only the bare fileId (e.g. "File not found:
# 13-atqi_..."), which the user cannot paste into a browser to check. If the
# input is already a Drive URL, echo it; if it is a bare ID, build the viewer
# URL; otherwise return it unchanged.
.gdriveBrowserUrl <- function(url) {
  u <- tryCatch(as.character(url)[1], error = function(e) NA_character_)
  if (length(u) != 1L || is.na(u) || !nzchar(u)) return(NA_character_)
  if (isTRUE(tryCatch(isGoogleDriveURL(u), error = function(e) FALSE))) return(u)
  if (isTRUE(tryCatch(isGoogleID(u), error = function(e) FALSE))) return(googledriveIDtoHumanURL(u))
  u
}

# Re-raise a googledrive metadata-access error with the full (pasteable) URL up
# front, preserving the original error detail (404 reason/location etc.).
.stopGoogleDriveAccess <- function(url, e) {
  browserUrl <- .gdriveBrowserUrl(url)
  tried <- tryCatch(.gdriveLastAuth$attempts, error = function(e) character())
  authNote <- if (length(tried)) {
    paste0("\n  Authenticated access was tried first and failed:\n    ",
           paste(tried, collapse = "\n    "), "\n  ")
  } else ""
  stop("Could not access the Google Drive resource:\n  ",
       if (!is.na(browserUrl)) browserUrl else url,
       "\n  (open it in a browser to confirm it exists and is shared ",
       "'Anyone with the link')", authNote, "\n  ",
       conditionMessage(e), call. = FALSE)
}

# Does the downloaded file look like Google's HTML interstitial (sign-in page or
# virus-scan-warning download form) rather than the requested bytes?
.looksLikeGoogleInterstitial <- function(file) {
  if (!file.exists(file) || file.size(file) == 0) return(FALSE)
  # Read raw bytes (the file may be binary, e.g. a zip) and match on bytes so a
  # non-UTF-8 payload can't trip locale-translation warnings/errors in grepl().
  raw <- readBin(file, what = "raw", n = 4096L)
  txt <- rawToChar(raw[raw != as.raw(0L)])
  grepl("<!doctype html|<html", txt, ignore.case = TRUE, useBytes = TRUE) &&
    grepl("drive\\.usercontent\\.google\\.com|download-form|ServiceLogin|virus scan",
          txt, ignore.case = TRUE, useBytes = TRUE)
}

# Parse the hidden form inputs (id, export, confirm, uuid) from Drive's large-file
# interstitial so the download can be resubmitted with the one-time token.
.parseGoogleConfirm <- function(file) {
  html <- tryCatch(paste(readLines(file, warn = FALSE), collapse = " "),
                   error = function(e) "")
  inputs <- regmatches(html, gregexpr("<input[^>]*>", html, perl = TRUE))[[1]]
  out <- list()
  for (inp in inputs) {
    nm <- regmatches(inp, regexpr('(?<=name=")[^"]*', inp, perl = TRUE))
    vl <- regmatches(inp, regexpr('(?<=value=")[^"]*', inp, perl = TRUE))
    if (length(nm) && length(vl) && nzchar(nm)) out[[nm]] <- vl
  }
  out
}

#' Apply the user-supplied URL remap hook
#'
#' Internal. Consults `getOption("reproducible.urlRemap")`. When that option is a
#' function, it is called as `fn(url, filename)` once the target `filename` has
#' been resolved (which, for Google Drive URLs, requires the `drive_get()` lookup
#' in `assessGoogle()`). The function may return a replacement URL to download
#' from instead. A `NULL` return, a non-character or empty return, a return
#' identical to the original `url`, or *any error* (which emits a `warning()`
#' rather than failing the download) all mean "keep the original url". This way a
#' broken remap can never break a download.
#'
#' @param url The original (resolved) URL.
#' @param filename The resolved target filename, passed to the hook so the user
#'   can remap based on filename, the original url, or both.
#' @param verbose Numeric verbosity level.
#' @return A length-one character URL to download from (possibly the original).
#' @keywords internal
#' @rdname dot-applyUrlRemap
.applyUrlRemap <- function(url, filename, verbose = getOption("reproducible.verbose", 1)) {
  fn <- .urlRemapFn()
  if (is.null(fn)) {
    return(url)
  }
  newUrl <- tryCatch(
    fn(url, filename),
    error = function(e) {
      warning("reproducible.urlRemap function failed; using original url.\n  ",
              conditionMessage(e), call. = FALSE)
      NULL
    }
  )
  if (is.null(newUrl) || !is.character(newUrl) || length(newUrl) != 1L ||
      is.na(newUrl) || !nzchar(newUrl) || identical(newUrl, url)) {
    return(url)
  }
  messagePreProcess("URL remapped via 'reproducible.urlRemap':\n  ", url, "\n  -> ", newUrl,
                    verbose = verbose)
  ## remembered so dlGeneric() still treats it as remapped when it is handed the mirror url later
  .pkgEnv[["remappedUrls"]] <- union(.pkgEnv[["remappedUrls"]], newUrl)
  newUrl
}

#' Resolve the `reproducible.urlRemap` option to a remap function
#'
#' Internal. The `reproducible.urlRemap` option may be set to any of:
#'   * `NULL` -- no remapping;
#'   * a `function(url, filename)` (e.g. built with [makeUrlRemap()]);
#'   * a `data.frame`/`data.table` manifest with `filename` and `url` columns; or
#'   * a length-one character path or URL to a CSV with those columns.
#' This returns a single `function(url, filename)` (or `NULL`). For the
#' `data.frame`/character forms it builds the function once via [makeUrlRemap()]
#' and caches it (keyed on the option value), so the lookup is not rebuilt -- and
#' a CSV path/URL is not re-read -- on every download. An invalid option value is
#' ignored with a warning (returns `NULL`), so it can never break a download.
#'
#' @param opt The current value of the `reproducible.urlRemap` option.
#' @return A `function(url, filename)` or `NULL`.
#' @keywords internal
#' @rdname dot-urlRemapFn
.urlRemapFn <- function(opt = getOption("reproducible.urlRemap")) {
  if (is.null(opt)) return(NULL)
  if (is.function(opt)) return(opt)

  # data.frame manifest or CSV path/URL: build (and cache) the remap function.
  cache <- .pkgEnv[["urlRemapCache"]]
  if (!is.null(cache) && identical(cache$key, opt)) return(cache$fn)

  fn <- tryCatch({
    if (is.data.frame(opt)) {
      makeUrlRemap(opt)
    } else if (is.character(opt) && length(opt) == 1L && nzchar(opt)) {
      makeUrlRemap(utils::read.csv(opt, stringsAsFactors = FALSE))
    } else {
      stop("must be NULL, a function, a data.frame manifest, or a CSV path/URL")
    }
  }, error = function(e) {
    warning("reproducible.urlRemap is invalid; ignoring it.\n  ",
            conditionMessage(e), call. = FALSE)
    NULL
  })
  .pkgEnv[["urlRemapCache"]] <- list(key = opt, fn = fn)
  fn
}

#' Build a URL remap function from a manifest
#'
#' Convenience constructor for the `reproducible.urlRemap` option (see
#' [preProcess()]). Given a `data.frame` with (at least) columns `filename` and
#' `url`, it returns a function `function(url, filename)` suitable for
#' `options(reproducible.urlRemap = ...)`. The returned function matches on the
#' basename of the resolved `filename`: when a manifest row's `filename` matches,
#' its `url` is returned, so the download is redirected there (and, if that URL
#' supports HTTP Range requests, the parallel download path applies). When there
#' is no match it returns `NULL`, so the original URL is kept.
#'
#' An optional `id` column (also accepted as `googledriveId`, `googledrive_id`,
#' `driveId` or `gid`) holding the Google Drive file id enables a **secondary**
#' match by id: when the resolved `filename` is unavailable — e.g. an
#' unauthenticated session that cannot read a Drive file's metadata — the id is
#' parsed from the Drive `url` and matched against this column. This lets a
#' download be redirected to the (public) mirror with no authentication at all.
#'
#' An optional `type` column (`"file"`/`"dir"`) enables **directory remaps**: a
#' `"dir"` row maps a Google Drive *folder* id (`id` column) to a bucket
#' prefix-listing URL (its `url`). When `preProcess()` downloads such a folder, it
#' enumerates the folder's files without `googledrive::drive_ls()`, so listing the
#' folder needs no authentication. The dir row is answered from the manifest's own
#' file rows whose `url` lies directly under that prefix (the `?prefix=` value, or
#' the `url` itself); the bucket listing is fetched only when no file row matches,
#' so a bucket that denies anonymous listing still works. Rows
#' without a `type` column (or with `type = "file"`) are ordinary file remaps,
#' unchanged. `buckethost::makeMirrorManifest(directories = TRUE)` emits such a
#' manifest.
#'
#' The manifest itself — and the responsibility for keeping it current — lives
#' with the user (for example, a community-maintained mirror manifest);
#' `reproducible` hard-codes no mirror URLs.
#'
#' Calling `makeUrlRemap()` yourself is optional: you can also assign the manifest
#' `data.frame` (or a CSV path/URL) directly to the option, e.g.
#' `options(reproducible.urlRemap = read.csv("manifest.csv"))`, and `reproducible`
#' will build (and cache) the remap function internally. See the `urlRemap` entry
#' in [reproducibleOptions()].
#'
#' @param manifest A `data.frame` (or `data.table`) with at least the character
#'   columns `filename` and `url`. `filename` is matched against the basename of
#'   the file being downloaded. An optional `id` column (Google Drive file id) is
#'   matched secondarily, by the id parsed from the Drive `url`, when no filename
#'   is available (e.g. an unauthenticated Drive download). An optional `type`
#'   column (`"file"`/`"dir"`) marks directory-remap rows (a Drive folder id ->
#'   bucket prefix-listing URL), used to enumerate a Drive folder from the public
#'   bucket without authentication.
#'
#' @return A function of `(url, filename)` returning a replacement URL, or `NULL`
#'   to keep the original.
#' @seealso [preProcess()] for the `reproducible.urlRemap` option.
#' @export
#' @examples
#' manifest <- data.frame(
#'   filename = "SCANFI_att_biomass_2010_v2_20260119.tif",
#'   url = paste0(
#'     "https://object-arbutus.cloud.computecanada.ca/predictiveecology/",
#'     "SCANFI_v2/2010/SCANFI_att_biomass_2010_v2_20260119.tif"
#'   )
#' )
#' remap <- makeUrlRemap(manifest)
#'
#' # matched by basename, whatever the original url was
#' remap("https://drive.google.com/file/d/abc123/view",
#'       "SCANFI_att_biomass_2010_v2_20260119.tif")
#' remap("https://example.com/other.tif", "other.tif") # NULL -- keep original
#'
#' # to apply it to every download in a session:
#' #   options(reproducible.urlRemap = remap)
makeUrlRemap <- function(manifest) {
  needed <- c("filename", "url")
  if (!is.data.frame(manifest) || !all(needed %in% colnames(manifest))) {
    stop("'manifest' must be a data.frame with columns 'filename' and 'url'")
  }
  urls <- as.character(manifest[["url"]])

  # Optional `type` column marks *directory remap* rows: a Drive folder id mapped
  # to the bucket's prefix-listing URL (so a folder can be enumerated from the
  # public bucket, no auth). These are matched ONLY by folder id, via the `byDir`
  # map exposed as an attribute on the returned function (see `.driveDirRemap()`);
  # they are kept out of the file maps below so a folder id/name never remaps as
  # if it were a single downloadable file.
  isDirRow <- rep(FALSE, length(urls))
  if ("type" %in% colnames(manifest)) {
    isDirRow <- tolower(as.character(manifest[["type"]])) %in% "dir"
  }
  fileRow <- !isDirRow

  byName <- urls[fileRow]
  names(byName) <- basename2(as.character(manifest[["filename"]])[fileRow])
  # Drop rows with empty/NA key or value up front.
  keepN <- nzchar(names(byName)) & !is.na(byName) & nzchar(byName)
  byName <- byName[keepN]

  # Optional secondary lookup by Google Drive id. When present, a download can be
  # remapped even if the filename is unknown -- e.g. an unauthenticated session
  # that cannot resolve a Drive file's name -- by parsing the id out of the url.
  # Recognise a few likely column names.
  idCol <- intersect(c("id", "googledriveId", "googledrive_id", "driveId", "gid"),
                     colnames(manifest))
  byId <- character(0)
  byDir <- character(0)
  if (length(idCol)) {
    ids <- as.character(manifest[[idCol[[1]]]])
    byId <- urls[fileRow]
    names(byId) <- ids[fileRow]
    keepI <- nzchar(names(byId)) & names(byId) != "NA" & !is.na(byId) & nzchar(byId)
    byId <- byId[keepI]

    # Directory remap: folder id -> bucket prefix-listing URL.
    byDir <- urls[isDirRow]
    names(byDir) <- ids[isDirRow]
    keepD <- nzchar(names(byDir)) & names(byDir) != "NA" & !is.na(byDir) & nzchar(byDir)
    byDir <- byDir[keepD]
  }

  # Files of each dir row's folder, taken from the manifest's own file rows: those
  # whose url sits directly under the dir row's prefix (see `.dirPrefix()`).
  fileUrls <- urls[fileRow]
  fileNames <- basename2(as.character(manifest[["filename"]])[fileRow])
  dirFiles <- lapply(byDir, function(dirUrl) {
    prefix <- .dirPrefix(dirUrl)
    rest <- substring(fileUrls, nchar(prefix) + 1L)
    hit <- !is.na(fileUrls) & startsWith(fileUrls, prefix) & nzchar(rest) &
      !grepl("/", rest, fixed = TRUE)
    data.frame(name = ifelse(!is.na(fileNames[hit]) & nzchar(fileNames[hit]),
                             fileNames[hit], basename2(fileUrls[hit])),
               url = fileUrls[hit], size = rep(NA_real_, sum(hit)),
               stringsAsFactors = FALSE)
  })

  fn <- function(url, filename) {
    # Primary: match on the basename of the resolved filename (a single file). A
    # length != 1 `filename` (e.g. a Drive directory of several files) has no
    # single mirror URL, so it is skipped here.
    if (length(filename) == 1L && !is.na(filename) && nzchar(filename)) {
      hit <- byName[basename2(filename)]
      if (length(hit) == 1L && !is.na(hit)) return(unname(hit))
    }
    # Secondary: match on the Google Drive id parsed from the url. This lets an
    # unauthenticated caller (no resolved filename) still redirect to the mirror.
    if (length(byId) && length(url) == 1L && !is.na(url)) {
      id <- .extractDriveId(url)
      if (!is.na(id) && nzchar(id)) {
        hit <- byId[id]
        if (length(hit) == 1L && !is.na(hit)) return(unname(hit))
      }
    }
    NULL
  }
  # Directory-remap lookup (folder id -> prefix-listing URL) travels as an
  # attribute, since the remap function's contract returns a single file URL.
  # `.driveDirRemap()` reads it to enumerate a Drive folder from the bucket.
  attr(fn, "byDir") <- byDir
  attr(fn, "dirFiles") <- dirFiles
  fn
}

# The file-URL prefix (with trailing "/") that a dir row's `url` stands for: for a
# listing URL `<base>/?prefix=<key>&delimiter=/` it is `<base>/<decoded key>`;
# otherwise the url itself.
.dirPrefix <- function(dirUrl) {
  q <- regmatches(dirUrl, regexec("^([^?]*)\\?(?:.*&)?prefix=([^&]*)", dirUrl))[[1]]
  prefix <- if (length(q)) paste0(q[[2]], utils::URLdecode(q[[3]])) else dirUrl
  if (endsWith(prefix, "/")) prefix else paste0(prefix, "/")
}

# The files of a manifest-remapped Drive folder `url` as name/url/size: the
# manifest's own file rows under the dir row's prefix when there are any (so a
# bucket that denies anonymous ListBucket still works), otherwise the bucket
# listing at `listUrl`.
.mirrorDirFiles <- function(url, listUrl, fn = .urlRemapFn(),
                            verbose = getOption("reproducible.verbose", 1)) {
  mf <- attr(fn, "dirFiles", exact = TRUE)[[.extractDriveId(url)]]
  fromManifest <- NROW(mf) > 0L
  messagePreProcess("Listing Google Drive folder from its mirror (no auth)",
                    if (fromManifest) " using the urlRemap manifest" else "",
                    ":\n  ", url, "\n  -> ", listUrl, verbose = verbose)
  if (fromManifest) mf else .bucketDirList(listUrl, verbose = verbose)
}

# The bucket prefix-listing URL for a Drive folder `url`, from the active
# `reproducible.urlRemap`'s directory map (`makeUrlRemap()`'s `byDir`), or NA
# when the folder is not in the manifest. Matches by the id parsed from the url,
# so it needs no googledrive token.
.driveDirRemap <- function(url, fn = .urlRemapFn()) {
  if (is.null(fn)) return(NA_character_)
  byDir <- attr(fn, "byDir", exact = TRUE)
  if (is.null(byDir) || !length(byDir) || length(url) != 1L || is.na(url)) {
    return(NA_character_)
  }
  id <- .extractDriveId(url)
  if (is.na(id) || !nzchar(id)) return(NA_character_)
  hit <- byDir[id]
  if (length(hit) == 1L && !is.na(hit)) unname(hit) else NA_character_
}

# Enumerate the files directly under a bucket "directory" from its S3
# prefix-listing URL (`<base>/?prefix=.../&delimiter=/`). Parses the
# `ListBucketResult` XML's `<Contents>` entries with base regex (no xml2
# dependency); subfolders (`<CommonPrefixes>`) are ignored. Returns one row per
# file -- `name` (object key basename), `url` (the file's public URL), `size`
# (bytes) -- or a 0-row data.frame when the listing is empty/unreachable.
.bucketDirList <- function(listUrl, verbose = getOption("reproducible.verbose", 1)) {
  empty <- data.frame(name = character(0), url = character(0), size = numeric(0),
                      stringsAsFactors = FALSE)
  xml <- tryCatch(paste(readLines(listUrl, warn = FALSE), collapse = "\n"),
                  error = function(e) NA_character_)
  if (is.na(xml) || !nzchar(xml)) return(empty)
  keys <- regmatches(xml, gregexpr("<Key>(.*?)</Key>", xml, perl = TRUE))[[1]]
  keys <- sub("</Key>$", "", sub("^<Key>", "", keys))
  if (!length(keys)) return(empty)
  szs <- regmatches(xml, gregexpr("<Size>(.*?)</Size>", xml, perl = TRUE))[[1]]
  szs <- suppressWarnings(as.numeric(sub("</Size>$", "", sub("^<Size>", "", szs))))
  if (length(szs) != length(keys)) szs <- rep(NA_real_, length(keys))
  if (isTRUE(grepl("<IsTruncated>true</IsTruncated>", xml, fixed = FALSE))) {
    messagePreProcess("Bucket directory listing was truncated (>1000 objects); ",
                      "only the first page is used.", verbose = verbose)
  }
  # The file's public URL is `<base>/<key>`; `<base>/` is the listUrl up to '?'.
  baseSlash <- sub("\\?.*$", "", listUrl)
  data.frame(name = basename2(keys), url = paste0(baseSlash, keys),
             size = szs, stringsAsFactors = FALSE)
}

#' List a Google Drive folder, using a mirror listing when remapped
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' A remap-aware alternative to `googledrive::drive_ls()` for *listing* a Google
#' Drive folder's files. When the folder id is in the `reproducible.urlRemap`
#' manifest as a *directory remap* (a `type = "dir"` row; see [makeUrlRemap()]),
#' the files are enumerated from the public bucket listing with **no Google
#' authentication**. Otherwise it falls back to `googledrive::drive_ls()` (which
#' authenticates as usual). It is meant as a near drop-in for the common
#' `as.data.table(drive_ls(url))` pattern: filter the returned `name`s, then pass
#' the corresponding `url`s to [prepInputs()].
#'
#' @param url A Google Drive folder URL or bare id.
#' @param pattern Optional regular expression; only files whose `name` matches are
#'   kept (applied to both the mirror and Drive paths).
#' @param verbose Numeric verbosity level.
#'
#' @return A `data.table` with columns `name` (file name), `id` (the Google Drive
#'   file id when listed from Drive; `NA` on the mirror path), and `url` -- a URL
#'   to hand to [prepInputs()]: the public mirror URL when remapped, otherwise the
#'   Drive file URL. A 0-row table when the folder is empty/unreachable.
#'
#' @seealso [makeUrlRemap()] for the directory-remap manifest;
#'   `buckethost::makeMirrorManifest(directories = TRUE)` to build one.
#' @export
#' @examples
#' # A directory-remap manifest maps a Drive *folder* id to a bucket prefix-listing
#' # URL; build it with buckethost::makeMirrorManifest(directories = TRUE), or by
#' # hand (a `type = "dir"` row):
#' manifest <- data.frame(
#'   filename = "2020",
#'   url = paste0("https://object-arbutus.cloud.computecanada.ca/",
#'                "predictiveecology/?prefix=SCANFI_v2/2020/&delimiter=/"),
#'   id = "15T4HIFeqzwp0TuOuxmYoexuXdLFnCZBi",
#'   type = "dir"
#' )
#' remap <- makeUrlRemap(manifest)  # the "dir" row populates the folder-listing map
#'
#' # Then, with `options(reproducible.urlRemap = manifest)` set, a call such as
#' #   files <- listGoogleDriveFolder(
#' #     "https://drive.google.com/drive/folders/15T4HIFeqzwp0TuOuxmYoexuXdLFnCZBi")
#' # lists that folder from the public mirror with no drive_auth(), returning
#' # name/id/url columns to feed to prepInputs(); without a manifest it falls back
#' # to googledrive::drive_ls() (which authenticates as usual).
listGoogleDriveFolder <- function(url, pattern = NULL,
                                  verbose = getOption("reproducible.verbose", 1)) {
  listUrl <- .driveDirRemap(url)
  if (!is.na(listUrl)) {
    bf <- .mirrorDirFiles(url, listUrl, verbose = verbose)
    out <- data.table::data.table(name = bf$name, id = NA_character_, url = bf$url)
  } else {
    .requireNamespace("googledrive", stopOnFALSE = TRUE)
    d <- as.data.table(googledrive::with_drive_quiet(.gdriveLsFolder(url)))
    out <- data.table::data.table(
      name = d$name, id = d$id,
      url = paste0("https://drive.google.com/file/d/", d$id))
  }
  if (!is.null(pattern) && length(pattern) == 1L && nzchar(pattern)) {
    out <- out[grepl(pattern, out$name)]
  }
  out[]
}

# Extract a Google Drive file/folder id from a Drive URL or a bare id. Returns
# NA_character_ when none is found. Regex-based, so it needs no googledrive token
# (the point is to match a manifest by id when the file cannot be authenticated).
.extractDriveId <- function(url) {
  u <- tryCatch(as.character(url)[1], error = function(e) NA_character_)
  if (length(u) != 1L || is.na(u) || !nzchar(u)) return(NA_character_)
  if (isTRUE(tryCatch(isGoogleID(u), error = function(e) FALSE))) return(u)
  m <- regmatches(u, regexec("(?:/d/|[?&]id=|/folders/)([A-Za-z0-9_-]{15,})", u, perl = TRUE))[[1]]
  if (length(m) >= 2L && nzchar(m[[2]])) m[[2]] else NA_character_
}

#' Resolve and remap a URL early, before the COG fast-path
#'
#' Internal. Called near the top of [prepInputs()] so that a Google Drive URL can
#' be redirected to a Range-capable mirror *before* the COG fast-path decision.
#' [prepInputsCOG()] only triggers for `https://....tif`-style URLs, so a Drive
#' URL or bare Drive ID would otherwise never benefit from partial `/vsicurl/`
#' reads. When `reproducible.urlRemap` is set and `url` is a Drive URL/ID, this
#' resolves its filename (via the cached `assessGoogle()` `drive_get()` lookup)
#' and applies the remap; for plain HTTP(S) URLs it remaps on `basename(url)`.
#' With no remap set, or any failure resolving the Drive filename, the original
#' `url` is returned unchanged.
#'
#' @param url The original URL (a Google Drive URL, a bare Drive ID, or HTTP(S)).
#' @param verbose Numeric verbosity level.
#' @param ... May carry `team_drive`/`shared_drive` for the Drive lookup.
#' @return A length-one character URL (possibly the original).
#' @keywords internal
#' @rdname dot-remapUrlEarly
.remapUrlEarly <- function(url, verbose = getOption("reproducible.verbose", 1), ...) {
  if (is.null(url) || length(url) != 1L || isNULLorNA(url)) {
    return(url)
  }
  if (is.null(.urlRemapFn())) {
    return(url)
  }

  isGID <- tryCatch(isGoogleDriveURL(url) || isGoogleID(url), error = function(e) FALSE)
  if (isTRUE(isGID)) {
    # First try an id-based remap that needs neither authentication nor a
    # resolved filename: if the manifest lists this Drive id, redirect to the
    # (public) mirror and skip the Drive metadata lookup -- and its auth --
    # entirely. Only for single files (a folder has no single mirror URL), and a
    # no-op (falls through) when there is no id match or no id column.
    isDir <- tryCatch(isTRUE(isDirectory(url, FALSE)), error = function(e) FALSE)
    if (!isDir) {
      early <- .applyUrlRemap(url, filename = NA_character_, verbose = verbose)
      if (!identical(early, url)) {
        return(early)
      }
    }
    if (!requireNamespace("googledrive", quietly = TRUE)) {
      return(url)
    }
    # Resolve the Drive ID -> filename (cached) so the manifest can match on it.
    df <- tryCatch(
      assessGoogle(url, verbose = verbose - 1, team_drive = getTeamDrive(list(...))),
      error = function(e) NULL
    )
    if (is.null(df)) {
      return(url)
    }
    filename <- basename2(df)
  } else if (grepl("^https?://", url)) {
    filename <- basename2(url)
  } else {
    return(url)
  }
  # Only remap a single resolved file. A Google Drive *directory* resolves to
  # several filenames; there is no single mirror URL for a folder, so leave it
  # to the normal per-file download path.
  if (length(filename) != 1L || !nzchar(filename)) {
    return(url)
  }
  .applyUrlRemap(url, filename, verbose = verbose)
}

#' Download file from generic source url
#'
#' @param url  The url (link) to the file.
#' @param targetFile Optional basename to give the downloaded file. When supplied
#'   (e.g. by [dlGoogle()] after a URL remap) the file is named with this rather
#'   than `basename(url)`, so the rest of the pipeline sees the expected filename.
#' @param applyRemap Logical. When `TRUE` (default) the `reproducible.urlRemap`
#'   hook is consulted here. Callers that have already applied the remap (e.g.
#'   [dlGoogle()] delegating a remapped Drive URL) pass `FALSE` to avoid a
#'   second call.
#'
#' @author Eliot McIntire and Alex Chubaty
#' @keywords internal
#' @importFrom utils download.file
#' @inheritParams preProcess
dlGeneric <- function(url, destinationPath, targetFile = NULL, applyRemap = TRUE,
                      verbose = getOption("reproducible.verbose", 1)) {
  if (missing(destinationPath)) {
    destinationPath <- tempdir2(rndstr(1, 6))
  }

  haveTarget <- !is.null(targetFile) && length(targetFile) == 1 && nzchar(targetFile)
  # `wasRemapped` records whether this URL came from the `reproducible.urlRemap`
  # hook -- either remapped here, or handed in already-remapped via
  # `applyRemap = FALSE` (the only such caller is the Google Drive path recursing
  # with its mirror URL). The parallel ranged path is used ONLY for remapped
  # (mirror) URLs, never for an arbitrary range-capable origin server: such a
  # server may cap concurrent connections per IP, in which case parallel streams
  # all stall and the download is far slower than a single stream.
  wasRemapped <- !isTRUE(applyRemap)
  if (isTRUE(applyRemap)) {
    filename <- if (haveTarget) basename2(targetFile) else basename2(url)
    remappedUrl <- .applyUrlRemap(url, filename, verbose = verbose)
    ## a url remapped earlier (prepInputs()/preProcess() remap before downloading) maps to itself here
    wasRemapped <- !identical(remappedUrl, url) || url %in% .pkgEnv[["remappedUrls"]]
    url <- remappedUrl
  }

  bn <- if (haveTarget) basename2(targetFile) else basename2(url)
  bn <- gsub("\\?|\\&", "_", bn) # causes errors with ? and maybe &
  destFile <- file.path(destinationPath, bn)

  res <- .dlGenericFetch(url, destinationPath, destFile, bn, wasRemapped, verbose)
  ## The bytes just written are the bytes at `url`: the one place they can be checked against what
  ## the server's answer to this GET says they are; see .dlVerifyHash().
  expected <- attr(res, "remoteHash")
  attr(res, "remoteHash") <- NULL
  if (!is.null(expected))
    tryCatch(
      .dlVerifyHash(expected, url, destinationPath, destFile, bn, wasRemapped, verbose),
      error = function(e) {
        if (inherits(e, "reproducibleHashMismatch")) stop(e)
        messagePreProcess("The download of ", url, " could not be checked against the hash the ",
                          "server gives for it (", conditionMessage(e), "); it is kept",
                          verbose = verbose)
      })
  res
}

## Check `destFile`, just downloaded from `url`, against `expected` (list(algorithm, hash)). A
## mismatch is fetched once more, to another name, so the first copy stays if that fails. A
## server's hex ETag is not always a content hash (Gitea, GitLab and Hugging Face give a git blob
## hash), so a second copy equal to the first is accepted; only two different copies, neither
## matching its ETag, stop with an error of class `reproducibleHashMismatch`. A path with no answer
## to hash (a resumed or ranged download) is not checked. The check never fails a download
## otherwise: dlGeneric() catches any other error from it.
.dlVerifyHash <- function(expected, url, destinationPath, destFile, bn, wasRemapped, verbose) {
  first <- .dlDigest(destFile, expected$algorithm)
  ## no digest (the file is gone, or unreadable): nothing to compare, so nothing to decide
  if (is.na(first)) return(invisible())
  if (identical(first, tolower(expected$hash))) {
    .dlNoteVerified(destFile, expected$algorithm, first)
    return(invisible())
  }
  messagePreProcess("The download of ", url, " does not match the ", expected$algorithm,
                    " the server gives for it; downloading it again", verbose = verbose)
  ## a name of its own: other processes may be downloading `url` into this folder as well
  destFile2 <- tempfile(pattern = paste0(".again.", bn, "."), tmpdir = destinationPath)
  on.exit(unlink(destFile2), add = TRUE)
  again <- tryCatch(.dlGenericFetch(url, destinationPath, destFile2, bn, wasRemapped, verbose),
                    error = function(e) e)
  if (inherits(again, "error")) {
    messagePreProcess("The second download of ", url, " failed (", conditionMessage(again),
                      "); the first is kept", verbose = verbose)
    return(invisible())
  }
  ## the second copy is checked against its own answer; the first one's when it gave none
  h2 <- attr(again, "remoteHash")
  if (is.null(h2)) h2 <- expected
  second <- .dlDigest(destFile2, h2$algorithm)
  if (is.na(second)) {
    messagePreProcess("The second download of ", url, " could not be read; the first is kept",
                      verbose = verbose)
    return(invisible())
  }
  if (identical(second, tolower(h2$hash))) {
    if (.renameOver(destFile2, destFile)) .dlNoteVerified(destFile, h2$algorithm, second)
  } else if (identical(second, first)) {
    .dlNoteVerified(destFile, expected$algorithm, first, kind = "twice",
                    etag = tolower(expected$hash))
    messagePreProcess("The ETag the server gives for ", url, " is not a content hash; ",
                      "the file is the same on a second download, so it is kept",
                      verbose = verbose)
  } else {
    ## only the copy this call examined: another process may have put a good one in its place
    if (identical(.dlDigest(destFile, expected$algorithm), first)) unlink(destFile)
    stop(structure(class = c("reproducibleHashMismatch", "error", "condition"), list(
      message = paste0("The file downloaded from ", url, " does not match the ", expected$algorithm,
                       " the server gives for it, and ", .txtHashMismatch, ". Expected ",
                       expected$hash, ", got ", first, " and ", second, "."),
      call = NULL)))
  }
  invisible()
}

## One attempt at the download of `url` to `destFile`; see dlGeneric().
.dlGenericFetch <- function(url, destinationPath, destFile, bn, wasRemapped, verbose) {
  # Feature A: parallel ranged download. Used ONLY for URLs that the
  # `reproducible.urlRemap` hook redirected to a (Range-capable) mirror -- see
  # `wasRemapped` above. When eligible, it engages if the server advertises
  # `Accept-Ranges: bytes` and the file exceeds the threshold; it can be forced
  # off with `reproducible.parallel.streams = 1L`. Any failure (including a mirror
  # that turns out to cap concurrency) falls through to the single-stream path
  # below, which is byte-for-byte unchanged, so checksums are unaffected.
  pp <- if (isTRUE(wasRemapped)) .useParallelDownload(url, verbose = verbose) else list(use = FALSE, info = NULL)
  if (isTRUE(pp$use)) {
    streams <- .parallelDownload()
    messagePreProcess("Downloading ", url, " using ", streams,
                      " ranged parts (capped at ",
                      .parallelMaxConnections(), " concurrent connections) ...", verbose = verbose)
    ok <- tryCatch(
      .parallelRangedDownload(url, destFile, pp$info$size, n = streams, verbose = verbose),
      error = function(e) {
        messagePreProcess("Parallel download failed (", conditionMessage(e),
                          "); falling back to single stream.", verbose = verbose)
        FALSE
      }
    )
    if (isTRUE(ok)) {
      return(list(destFile = destFile))
    }
    if (file.exists(destFile)) unlink(destFile) # clean partial before fallback
  }

  # if (suppressWarnings(httr::http_error(url))) ## TODO: http_error is throwing warnings
  #   stop("Can not access url ", url)

  messagePreProcess("Downloading ", url, " ...", verbose = verbose)

  respHash <- NULL # the hash the server gives in its answer, when there is one
  needDwnFl <- TRUE # this will try download.file if no httr2 or httr2 fails
  ## The body goes to a temporary name beside `destFile` and is renamed onto it only once it is
  ## known to be complete. Written straight to `destFile`, an attempt that died part-way left a
  ## short file at the final name for the next step to pick up.
  partFile <- tempfile(pattern = paste0(".", bn, "."), tmpdir = destinationPath, fileext = ".part")
  on.exit(unlink(partFile), add = TRUE)
  # R version 4.1.3 doesn't have httr2 that can do these steps; httr2 is too old, I believe

  if (.requireNamespace("httr2") && .requireNamespace("curl")) {
    for (i in 1:2) {
      totalTimeout <- getOption("reproducible.timeout", 12000)
      # `connecttimeout` is the cap on *establishing* the connection (TLS
      # handshake etc.), NOT the overall download time. It must stay short so a
      # stalled/flaky handshake fails quickly and gets retried, instead of hanging
      # for the full `reproducible.timeout` (which can be hours -- a slow/failing
      # SSL connect was freezing sessions for many minutes). Mirrors the parallel
      # path's `reproducible.parallel.connecttimeout`. The overall request timeout
      # (`req_timeout`) stays at `totalTimeout`.
      req <- httr2::request(url) |>
        httr2::req_timeout(totalTimeout) |>
        httr2::req_options(
          connecttimeout = as.integer(getOption("reproducible.connecttimeout", 30L))[1]
        )
      ## GitHub answers 618 ("jwt:expired") when the signed redirect of a release asset has expired;
      ## a fresh request to the same url gets a new one. httr2's default retries only 429 and 503;
      ## a 408, 500, 502 or 504 is as brief.
      req <- req |> httr2::req_retry(
        max_tries = 3L,
        is_transient = function(resp)
          httr2::resp_status(resp) %in% c(408L, 429L, 500L, 502L, 503L, 504L, 618L),
        backoff = function(i) i
      )
      ua <- .dlUserAgent(i)
      if (!is.null(ua))
        req <- req |> httr2::req_user_agent(ua)
      # Progress reporting. httr2::req_progress() draws a cli progress bar, which
      # is great in a dynamic terminal but emits *nothing* in non-interactive /
      # non-dynamic sessions (logged runs, CI, a SpaDES simInit) -- so a large
      # download there is completely silent until it finishes. In those sessions,
      # stream the body ourselves and report progress through messagePreProcess()
      # (which flows through the calling app's message handler and is timestamped);
      # see .dlHttr2Stream(). Keep the native cli bar for dynamic terminals where
      # it updates nicely in place.
      streamProg <- isTRUE(verbose > 0) &&
        !isTRUE(tryCatch(cli::is_dynamic_tty(), error = function(e) FALSE)) &&
        exists("req_perform_connection", envir = asNamespace("httr2")) &&
        exists("resp_stream_raw", envir = asNamespace("httr2"))
      if (isTRUE(verbose > 0) && !streamProg) {
        # req_progress is not in the binary httr2 available for R version 4.1.3; fails on CRAN checks
        # Also wrap in tryCatch: cli's app$styles can be NULL/NA in parallel/non-interactive contexts
        req <- tryCatch({
          reqProgress <- get("req_progress", envir = asNamespace("httr2"))
          req |> reqProgress()
        }, error = function(e) req)
      }

      # NOTE: do not round-trip the url through httr2::url_parse()/url_build()
      #   (which an argument-less `req_url_query()` does): it percent-encodes `@`
      #   in a path, and a CDN that versions by `@` -- jsDelivr's
      #   /gh/user/repo@ref/file -- then answers 400 Invalid URL.
      reqq <- req
      resp <- tryCatch(
        if (streamProg) {
          .dlHttr2Stream(reqq, partFile, verbose = verbose)
        } else {
          reqq |> httr2::req_perform(path = partFile)
        },
        httr2_http = function(e) {
          # A Cloudflare browser check needs JavaScript; no retry or user agent
          # gets past it, so say so instead of reporting a generic HTTP error.
          if (identical(httr2::resp_header(e$resp, "cf-mitigated"), "challenge")) {
            unlink(partFile)
            stop(.txtBrowserChallenge, call. = FALSE)
          }
          stop(e)
        },
        error = function(e) {
          # The transfer died part-way through the body (e.g. curl error 18
          # "transfer closed with outstanding read data remaining", or 92, an
          # HTTP/2 stream reset): some servers cut every connection at a fixed
          # byte count. If bytes arrived and the server takes Range requests,
          # fetch the rest instead of failing. Otherwise the error stands.
          if (isTRUE(file.size(partFile) > 0) &&
              .dlResume(url, partFile, verbose = verbose)) {
            return(NULL)
          }
          stop(e)
        }
      )
      if (is.null(resp)) { # cut short, then completed by .dlResume()
        if (!.renameOver(partFile, destFile))
          stop("Download of ", url, " could not be moved into place at ", destFile, call. = FALSE)
        needDwnFl <- FALSE
        break
      }
      # Detect an HTML "Request Rejected" page (some servers return it with HTTP
      # 200). For the streamed path read only the head of the file rather than the
      # whole (possibly multi-GB) body into a string.
      a <- if (streamProg) .dlRejectionProbeFile(partFile) else httr2::resp_body_string(resp)
      isRjcted <- grepl("Request Rejected", a)
      if (!isTRUE(any(isRjcted)) && !httr2::resp_is_error(resp)) {
        tryCatch(.dlCheckSize(partFile, resp, url), error = function(e) {
          # fewer bytes than Content-Length, without a transfer error: resume as above
          got <- file.size(partFile)
          expected <- suppressWarnings(as.numeric(httr2::resp_header(resp, "content-length")))
          if (!(isTRUE(got > 0) && isTRUE(got < expected) &&
                .dlResume(url, partFile, size = expected, verbose = verbose)))
            stop(e)
        })
        if (!.renameOver(partFile, destFile))
          stop("Download of ", url, " could not be moved into place at ", destFile, call. = FALSE)
        respHash <- tryCatch(.dlResponseHash(resp, url), error = function(e) NULL)
        needDwnFl <- FALSE
        break
      }
    }
  } else {
    messagePreProcess("If downloads fail; please install httr2 and try again")
  }

  if (needDwnFl) {
    ua <- .dlUserAgent(3L)
    out <- try(if (is.null(ua)) download.file(url, destfile = partFile, mode = "wb")
               else download.file(url, destfile = partFile, mode = "wb", headers = c("User-Agent" = ua)))
    if (is(out, "try-error") || !.renameOver(partFile, destFile)) {
      unlink(partFile)
      stop(.txtDownloadFailedFn("httr2"))
      # stop("Download failed; try rerunning after installing 'httr2' package.")
    }
  }

  structure(list(destFile = destFile), remoteHash = respHash)
}

## The content hash the server's answer to a GET gives (list(algorithm, hash)), or NULL when there
## is none to check against: a Google url, an opaque ETag, or an ETag that is not the md5 of the
## bytes received (an encoded body, which curl decodes; server-side encryption).
.dlResponseHash <- function(resp, url) {
  if (!grepl("^https?://", url) || isGoogleDriveURL(url) || isGoogleID(url) ||
      isGoogleDownloadURL(url)) return(NULL)
  h <- httr2::resp_headers(resp)
  enc <- h[["content-encoding"]]
  if ((!is.null(enc) && !identical(tolower(enc), "identity")) ||
      !is.null(h[["x-amz-server-side-encryption-customer-algorithm"]]) ||
      isTRUE(grepl("kms", h[["x-amz-server-side-encryption"]])))
    return(NULL)
  etag <- h[["etag"]]
  if (length(etag) != 1L || is.na(etag) || !nzchar(etag)) return(NULL)
  hash <- gsub('^"|"$', "", etag)
  algo <- .classifyRemoteHashAlgo(hash)
  if (identical(algo, "etag-opaque")) return(NULL)
  list(algorithm = algo, hash = hash)
}

.dlDigest <- function(file, algo)
  tolower(tryCatch(.digest(file, algo = algo, quickCheck = FALSE),
                   error = function(e) NA_character_))

## What the download check found out about a file, kept for pp_download() (which clears it): by
## the file's size, modification time and name, which a rename or hard link into the destination
## keeps. `kind` is "verified" (the bytes have the hash the server gave) or "twice" (they do not, but
## a second download of the url gave the same bytes, so the ETag is not a content hash; `etag` is it).
.dlNoteVerified <- function(file, algo, hash, kind = "verified", etag = NULL)
  .pkgEnv[["dlVerified"]][[.dlFileKey(file)]] <-
    list(algorithm = algo, hash = tolower(hash), kind = kind, etag = etag)

.dlFileKey <- function(file)
  paste(file.size(file), format(as.numeric(file.mtime(file)), digits = 17), basename(file),
        sep = "|")

## Make the note of `from` the note of `to`, a file made from it (by a new name).
.dlCarryNote <- function(from, to) {
  note <- .dlNote(from)
  if (!is.null(note) && file.exists(to)) .pkgEnv[["dlVerified"]][[.dlFileKey(to)]] <- note
}

.dlNote <- function(file) .pkgEnv[["dlVerified"]][[.dlFileKey(file)]]

## Do the bytes of `file` have `hash` (made with `algo`)? Known from the download check when it
## was done (its digest is not repeated); digested otherwise (a resumed download, Google Drive).
.dlIsVerified <- function(file, algo, hash) {
  known <- .dlNote(file)
  if (!is.null(known) && identical(known$algorithm, algo))
    return(identical(known$hash, tolower(hash)))
  identical(.dlDigest(file, algo), tolower(hash))
}

## The user agent for try `i` of dlGeneric(). With the package default, only the first try sends it: some sites
## refuse it, so later tries go without. A user agent the user set is sent on every try: a site that needs it
## (NRCan's download host answers 403 to a .tif without a browser one) would otherwise refuse each retry.
## (The download.file() fallback passes it in `headers`, which methods "wget" and "curl" ignore.)
.dlUserAgent <- function(i) {
  ua <- getOption("reproducible.useragent")
  if (is.null(ua)) return(NULL)
  if (i == 1L || !identical(ua, .defaultUserAgent)) ua else NULL
}

.defaultUserAgent <- "https://github.com/PredictiveEcology/reproducible"

#' Stream an httr2 download to a file, reporting progress via `messagePreProcess`
#'
#' `httr2::req_progress()` draws a cli progress bar, which is silent in
#' non-interactive / non-dynamic sessions (logged runs, CI, a SpaDES `simInit`)
#' and writes straight to the terminal -- so there a large download shows no
#' output at all until it completes. This streams the response body to `destFile`
#' in chunks and emits a periodic progress line through [messagePreProcess()]
#' instead, which flows through the calling app's message handler (and is
#' timestamped by, e.g., SpaDES.core's logging). Errors (including HTTP error
#' statuses, which [httr2::req_perform_connection()] raises just like
#' [httr2::req_perform()]) propagate to the caller unchanged. Returns the httr2
#' response object (its body already consumed to `destFile`).
#'
#' @param req An [httr2::request()].
#' @param destFile Destination file path.
#' @param verbose Numeric verbosity level.
#' @return The httr2 response (invisibly used by the caller for status checks).
#' @noRd
.dlHttr2Stream <- function(req, destFile, verbose = getOption("reproducible.verbose", 1)) {
  resp <- httr2::req_perform_connection(req)
  on.exit(try(close(resp), silent = TRUE), add = TRUE)
  total <- suppressWarnings(as.numeric(httr2::resp_header(resp, "content-length")))
  if (length(total) != 1L || is.na(total) || total <= 0) total <- NA_real_
  totTxt <- if (!is.na(total)) paste0(" / ", .humanBytes(total)) else ""

  con <- file(destFile, "wb")
  conOpen <- TRUE
  on.exit(if (conOpen) try(close(con), silent = TRUE), add = TRUE)

  interval <- getOption("reproducible.downloadProgressInterval", 2)
  t0 <- Sys.time()
  lastMsg <- t0
  got <- 0
  shownAny <- FALSE
  repeat {
    chunk <- httr2::resp_stream_raw(resp, kb = 512L)
    if (length(chunk) == 0L) break
    writeBin(chunk, con)
    got <- got + length(chunk)
    now <- Sys.time()
    if (as.numeric(difftime(now, lastMsg, units = "secs")) >= interval) {
      elapsed <- as.numeric(difftime(now, t0, units = "secs"))
      pct <- if (!is.na(total)) paste0(" (", round(100 * got / total), "%)") else ""
      rate <- if (elapsed > 0) paste0(" | ", .humanBytes(got / elapsed), "/s") else ""
      messagePreProcess("  downloaded ", .humanBytes(got), totTxt, pct, rate, verbose = verbose)
      lastMsg <- now
      shownAny <- TRUE
    }
  }
  close(con)
  conOpen <- FALSE
  ## writeBin() only warns when a write fails (a full disk, a quota), so the loop above runs to
  ## the end of the body while the file stops growing. The file must hold what was received.
  onDisk <- file.size(destFile)
  if (!isTRUE(onDisk == got))
    stop("Download incomplete: received ", got, " bytes but only ", onDisk,
         " were written to ", destFile, " (is the disk full?)", call. = FALSE)
  # Only emit the closing line if we already reported progress, i.e. the download
  # ran longer than one interval. Fast/instant downloads (e.g. a local `file://`
  # source, as in the test fixtures) then stay completely silent -- matching the
  # old req_perform() behaviour and keeping message snapshots deterministic --
  # while genuinely long downloads still get periodic lines plus this summary.
  if (isTRUE(shownAny)) {
    messagePreProcess("  downloaded ", .humanBytes(got), totTxt, " in ",
                      round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), "s",
                      verbose = verbose)
  }
  resp
}

#' Finish a download that was cut short, with HTTP Range requests
#'
#' Some servers end every connection after a fixed number of bytes, so a large
#' file never arrives in one transfer, however often it is retried. When the
#' server advertises `Accept-Ranges: bytes` (see [.probeRange()]), this asks for
#' the missing tail, `Range: bytes=<size of partFile>-`, and appends it to
#' `partFile`; a tail that is itself cut short is resumed again, up to
#' `getOption("reproducible.download.resumeTries", 5L)` requests in all. One
#' connection at a time. Only a `206` whose `Content-Range` starts at the first
#' missing byte is appended: a `200` (the server ignored the range, or, with
#' `If-Range`, the file changed) or any other answer ends the attempt, and the
#' caller reports the original failure.
#'
#' @param url The URL being downloaded.
#' @param partFile The partial download; appended to.
#' @param size The full size in bytes, if known (e.g. the `Content-Length` of
#'   the first response). Must agree with the server's answer to a HEAD request.
#' @param verbose Numeric verbosity level.
#' @return `TRUE` if `partFile` now holds the full `size` bytes, else `FALSE`.
#' @noRd
.dlResume <- function(url, partFile, size = NA_real_,
                      verbose = getOption("reproducible.verbose", 1)) {
  tries <- suppressWarnings(as.integer(getOption("reproducible.download.resumeTries", 5L))[1])
  if (is.na(tries) || tries < 1L) return(FALSE)
  if (!(.requireNamespace("httr2") && .requireNamespace("curl"))) return(FALSE)
  info <- .probeRange(url, verbose = verbose)
  if (!isTRUE(info$acceptRanges) || !isTRUE(info$size > 0)) return(FALSE)
  size <- as.numeric(size)[1]
  if (!is.na(size) && !isTRUE(size == info$size)) return(FALSE)
  size <- info$size
  ## If-Range makes a server send the whole (changed) file with 200, not a mismatched tail;
  ## only a strong validator is allowed there
  etag <- info$etag
  if (!is.null(etag) && (startsWith(etag, "W/") || !nzchar(etag))) etag <- NULL

  for (k in seq_len(tries)) {
    have <- file.size(partFile)
    if (is.na(have) || have <= 0 || have >= size) break
    messagePreProcess("Download stopped at ", .humanBytes(have), " of ", .humanBytes(size),
                      "; requesting the rest (", k, " of ", tries, ") ...", verbose = verbose)
    appended <- .dlAppendTail(url, partFile, from = have, etag = etag, verbose = verbose)
    if (!isTRUE(appended)) return(FALSE)
  }
  isTRUE(file.size(partFile) == size)
}

#' Append the body of a `206` answer to a partial download
#'
#' Helper of [.dlResume()]: requests `url` from byte `from` (with `If-Range:
#' etag` when given) into a temporary file beside `partFile`, and appends that
#' to `partFile` only if the answer is `206` and its `Content-Range` starts at
#' `from`. `curl::curl_fetch_disk()` keeps every byte received before a
#' transfer error, so a tail that is cut short again is appended as far as it
#' got.
#' @return `TRUE` if the answer was a matching `206` (its body, possibly
#'   incomplete, appended), `FALSE` otherwise (nothing written).
#' @noRd
.dlAppendTail <- function(url, partFile, from, etag = NULL,
                          verbose = getOption("reproducible.verbose", 1)) {
  h <- curl::new_handle()
  curl::handle_setopt(
    h, followlocation = TRUE,
    connecttimeout = as.integer(getOption("reproducible.connecttimeout", 30L))[1],
    timeout = as.integer(getOption("reproducible.timeout", 12000))[1]
  )
  ua <- getOption("reproducible.useragent")
  if (!is.null(ua)) curl::handle_setopt(h, useragent = ua)
  hdrs <- list(Range = paste0("bytes=", format(from, scientific = FALSE), "-"))
  if (!is.null(etag)) hdrs[["If-Range"]] <- etag
  curl::handle_setheaders(h, .list = hdrs)
  tailFile <- paste0(partFile, ".tail")
  on.exit(unlink(tailFile), add = TRUE)
  err <- tryCatch({
    curl::curl_fetch_disk(url, tailFile, handle = h)
    NULL
  }, error = function(e) e)
  d <- curl::handle_data(h)
  cr <- curl::parse_headers_list(d$headers)[["content-range"]]
  start <- if (is.null(cr)) NA_real_ else
    suppressWarnings(as.numeric(sub("^bytes\\s+([0-9]+)-.*$", "\\1", cr)))
  if (!identical(as.integer(d$status_code), 206L) || !isTRUE(start == from)) {
    messagePreProcess("  the server answered ",
                      if (isTRUE(d$status_code > 0)) d$status_code else conditionMessage(err),
                      if (!is.null(cr)) paste0(" (Content-Range: ", cr, ")"),
                      " instead of 206 from byte ", format(from, scientific = FALSE),
                      "; not resuming.", verbose = verbose)
    return(FALSE)
  }
  if (isTRUE(file.size(tailFile) > 0) && !isTRUE(file.append(partFile, tailFile)))
    stop("Could not append the rest of the download to ", partFile, call. = FALSE)
  if (!is.null(err)) messagePreProcess("  ", conditionMessage(err), verbose = verbose)
  TRUE
}

#' Stop if a downloaded file is shorter or longer than the server said
#'
#' The size is checked only when the server sent a `Content-Length` for the body as stored,
#' i.e. with no `Content-Encoding` (curl decompresses an encoded body, so its length differs).
#' @param file The downloaded file.
#' @param resp The httr2 response it came from.
#' @param url For the message.
#' @return `NULL`, invisibly; called for its error.
#' @noRd
.dlCheckSize <- function(file, resp, url) {
  enc <- httr2::resp_header(resp, "content-encoding")
  if (!is.null(enc) && !identical(tolower(enc), "identity")) return(invisible(NULL))
  expected <- suppressWarnings(as.numeric(httr2::resp_header(resp, "content-length")))
  if (length(expected) != 1L || is.na(expected)) return(invisible(NULL))
  got <- file.size(file)
  if (!isTRUE(got == expected))
    stop("Download of ", url, " is incomplete: ", got, " bytes written, but the server sent ",
         "Content-Length ", expected, call. = FALSE)
  invisible(NULL)
}

#' Read the head of a just-downloaded file to detect an HTML rejection page
#'
#' Some servers answer with HTTP 200 but an HTML "Request Rejected" body. Reading
#' the whole (possibly multi-GB) file into a string to check for this is wasteful;
#' the marker is at the very start, so read only the first few KB.
#' @param destFile Path to the downloaded file.
#' @param n Number of bytes to read.
#' @return A character scalar (the head of the file, NUL bytes stripped), or `""`.
#' @noRd
.dlRejectionProbeFile <- function(destFile, n = 4096L) {
  if (!file.exists(destFile)) return("")
  con <- file(destFile, "rb")
  on.exit(close(con))
  raw <- readBin(con, what = "raw", n = n)
  # Keep only printable ASCII so rawToChar() yields a valid string and the
  # downstream grepl() does not warn on a binary (e.g. zip) body. The marker we
  # look for ("Request Rejected") is ASCII, so this never masks a real rejection.
  raw <- raw[raw >= as.raw(9L) & raw <= as.raw(126L)]
  if (length(raw) == 0L) return("")
  rawToChar(raw)
}

#' Human-readable byte count (e.g. `"45.2 Mb"`)
#'
#' Thin wrapper around base R's `format.object_size` so download progress lines
#' read naturally regardless of magnitude. Non-finite input returns `"?"`.
#' @param n A number of bytes.
#' @return A character scalar.
#' @noRd
.humanBytes <- function(n) {
  if (length(n) != 1L || !is.finite(n)) return("?")
  format(structure(n, class = "object_size"), units = "auto")
}

#' Decide whether to use the parallel ranged download path
#'
#' Internal policy helper for Feature A, separated from the download mechanism so
#' it can be unit-tested without network access. The parallel path is **gated on
#' the opt-in `reproducible.urlRemap` being set**: if no remap function is set,
#' it is never used, regardless of `reproducible.parallel.streams`. When a remap
#' is set, the path is used only when `reproducible.parallel.streams > 1` (the
#' default is `48L`; set it to `1L` to disable), the \pkg{curl} and \pkg{httr2}
#' packages are available, the server advertises `Accept-Ranges: bytes`, and the
#' file is larger than `reproducible.parallel.threshold`. When that gate is not
#' met, the (potentially network-touching) [.probeRange()] call is skipped
#' entirely.
#'
#' @param url The resolved URL.
#' @param streams Number of parallel streams (`reproducible.parallel.streams`).
#' @param threshold Size threshold in bytes.
#' @param verbose Numeric verbosity level.
#' @return A list with `use` (logical) and `info` (the [.probeRange()] result, or
#'   `NULL` when the probe was skipped).
#' @keywords internal
#' @rdname dot-useParallelDownload
.useParallelDownload <- function(url,
                                 streams = .parallelDownload(),
                                 threshold = getOption("reproducible.parallel.threshold", 10 * 1024^2),
                                 verbose = getOption("reproducible.verbose", 1)) {
  # Opt-in gate: the parallel path exists ONLY to accelerate downloads that the
  # user has redirected to a Range-capable mirror. If `reproducible.urlRemap` is
  # not set, there is no opt-in and the parallel path is never used, regardless
  # of `reproducible.parallel.streams`. This is also a hard short-circuit before
  # any (potentially network-touching) probe.
  if (is.null(.urlRemapFn())) {
    return(list(use = FALSE, info = NULL))
  }
  # Capability gate -- deps present and not explicitly forced to single-stream.
  if (!(is.numeric(streams) && isTRUE(streams > 1L) &&
        .requireNamespace("curl") && .requireNamespace("httr2"))) {
    return(list(use = FALSE, info = NULL))
  }
  info <- .probeRange(url, verbose = verbose)
  use <- isTRUE(info$acceptRanges) && !is.na(info$size) && info$size > threshold
  list(use = use, info = info)
}

#' Probe a URL for size and HTTP Range support
#'
#' Internal helper for the parallel ranged download path. Sends a HEAD request
#' and reads `Content-Length` and `Accept-Ranges`. Any failure (HEAD not
#' supported, timeout, httr2 unavailable) returns `size = NA` /
#' `acceptRanges = FALSE`, which the caller treats as "use single-stream".
#'
#' @param url The URL to probe.
#' @param verbose Numeric verbosity level.
#' @return A list with `size` (numeric, bytes or `NA`), `acceptRanges`
#'   (logical) and `etag` (the `ETag` header, or `NULL`).
#' @keywords internal
#' @rdname dot-probeRange
.probeRange <- function(url, verbose = getOption("reproducible.verbose", 1)) {
  out <- list(size = NA_real_, acceptRanges = FALSE)
  if (!.requireNamespace("httr2")) {
    return(out)
  }
  resp <- tryCatch(
    {
      req <- httr2::request(url) |>
        httr2::req_method("HEAD") |>
        httr2::req_timeout(getOption("reproducible.timeout", 12000)) |>
        httr2::req_user_agent(getOption("reproducible.useragent"))
      httr2::req_perform(req)
    },
    error = function(e) NULL
  )
  if (is.null(resp) || httr2::resp_is_error(resp)) {
    return(out)
  }
  cl <- httr2::resp_header(resp, "content-length")
  ar <- httr2::resp_header(resp, "accept-ranges")
  out$etag <- httr2::resp_header(resp, "etag")
  if (!is.null(cl)) {
    out$size <- suppressWarnings(as.numeric(cl))
  }
  # "Accept-Ranges: bytes" => supported; "none" or absent => not supported
  out$acceptRanges <- !is.null(ar) && isTRUE(tolower(trimws(ar)) == "bytes")
  out
}

#' Format a duration in seconds as a compact human-readable string
#'
#' Internal helper for download progress reporting: `90` -> `"1m30s"`,
#' `3725` -> `"1h02m05s"`, `5` -> `"5s"`. A non-finite or negative input
#' (e.g. an ETA before there is any signal) returns `"--"`.
#'
#' @param secs Numeric, seconds.
#' @return A length-one character string.
#' @keywords internal
#' @rdname dot-formatDuration
.formatDuration <- function(secs) {
  if (length(secs) != 1L || !is.finite(secs) || secs < 0) {
    return("--")
  }
  secs <- round(secs)
  h <- secs %/% 3600L
  m <- (secs %% 3600L) %/% 60L
  s <- secs %% 60L
  if (h > 0L) {
    sprintf("%dh%02dm%02ds", h, m, s)
  } else if (m > 0L) {
    sprintf("%dm%02ds", m, s)
  } else {
    sprintf("%ds", s)
  }
}

# Maximum number of *simultaneous* connections for the parallel ranged download,
# and equivalently the number of byte-range parts the file is split into.
# Controlled by `reproducible.parallel.download`; always at least 1. This also
# bounds the burst of concurrent TLS handshakes, which is what some stacks --
# notably Windows -- reject when too many are opened at once.
## Degree of parallelism, by resource. These are deliberately NOT derived from
## the core count: network concurrency is bounded by bandwidth and per-connection
## server shaping, not by CPUs, and deriving it from `availableCores()` meant a
## user setting `mc.cores` to limit forking silently throttled downloads to one
## connection.
##
## `reproducible.parallel.streams`/`.maxConnections` are deprecated in favour of
## `reproducible.parallel.download`; the new option wins when both are set.
## R CMD check sets `_R_CHECK_LIMIT_CORES_`; CRAN policy allows at most 2
## simultaneous processes, and parallel::mclapply() errors outright above that
## ("N simultaneous processes spawned"). That is a limit on *processes*, so it
## binds every fork count we choose -- including the network-bound upload one,
## which otherwise deliberately ignores CPU settings.
.forkLimit <- function(n) {
  lim <- Sys.getenv("_R_CHECK_LIMIT_CORES_", "")
  if (nzchar(lim) && !identical(tolower(lim), "false")) n <- min(n, 2L)
  max(1L, as.integer(n))
}

.parallelOptInt <- function(x, min = 1L) {
  if (is.null(x)) return(NULL)
  x <- suppressWarnings(as.integer(x)[1])
  if (is.na(x)) NULL else max(min, x)
}

.parallelDownload <- function() {
  n <- .parallelOptInt(getOption("reproducible.parallel.download", NULL))
  if (is.null(n)) n <- .parallelOptInt(getOption("reproducible.parallel.streams", NULL))
  if (is.null(n)) n <- .parallelOptInt(getOption("reproducible.parallel.maxConnections", NULL))
  if (is.null(n)) 48L else n
}

.parallelUpload <- function() {
  n <- .parallelOptInt(getOption("reproducible.parallel.upload", NULL))
  .forkLimit(if (is.null(n)) 7L else n)
}

## Retained as the name used at the ranged-download call sites; concurrency and
## part count are now the same quantity.
.parallelMaxConnections <- function() {
  .parallelDownload()
}

#' Download a file in parallel using HTTP Range requests
#'
#' Internal helper for the opt-in parallel download path (Feature A). Splits
#' `[0, size)` into `n` contiguous byte ranges and fetches them concurrently
#' with one `curl` handle per part (each carrying its own `Range:` header) via
#' `curl`'s multi interface. On success the parts are concatenated **in order**
#' and the total size is verified to equal `size`, so the result is
#' byte-identical to a single-stream download. Returns `FALSE` (rather than
#' erroring) on any partial failure or size mismatch, so the caller can fall
#' back to single-stream.
#'
#' @param url The (already-resolved, range-capable) URL.
#' @param destFile The destination file path to assemble into.
#' @param size Total expected size in bytes (from [.probeRange()]).
#' @param n Number of parallel streams (`reproducible.parallel.streams`).
#' @param verbose Numeric verbosity level.
#' @return `TRUE` on verified success, otherwise `FALSE`.
#' @keywords internal
#' @rdname dot-parallelRangedDownload
.parallelRangedDownload <- function(url, destFile, size, n,
                                    verbose = getOption("reproducible.verbose", 1)) {
  .requireNamespace("curl", stopOnFALSE = TRUE)
  size <- as.numeric(size)
  if (!is.finite(size) || size <= 0) {
    return(FALSE)
  }
  n <- max(1L, as.integer(n))

  # Contiguous, non-overlapping byte ranges covering [0, size). Use a numeric
  # (double) sequence so files > .Machine$integer.max (2 GB) are handled.
  breaks <- unique(floor(seq(0, size, length.out = n + 1L)))
  lo <- breaks[-length(breaks)]
  hi <- c(breaks[-1] - 1)
  hi[length(hi)] <- size - 1 # last part runs to the final byte
  nParts <- length(lo)

  partFiles <- paste0(destFile, sprintf(".part%03d", seq_len(nParts)))
  on.exit(unlink(partFiles), add = TRUE)

  okPart <- logical(nParts)
  failMsg <- rep(NA_character_, nParts) # last failure reason per part (diagnostics)
  expected <- hi - lo + 1 # expected byte count for each part
  totOS <- structure(size, class = "object_size")

  # Compact, de-duplicated summary of why a set of parts failed, e.g.
  # "Couldn't connect to server (x44); Timeout was reached (x2)". Surfaced on
  # retries and on fallback so platform-specific failures (notably on Windows,
  # where opening many simultaneous connections can be refused) are visible
  # instead of silently triggering a single-stream fallback.
  reasonSummary <- function(idx) {
    msgs <- failMsg[idx]
    msgs <- msgs[!is.na(msgs) & nzchar(msgs)]
    if (!length(msgs)) return("no error detail reported")
    tab <- sort(table(msgs), decreasing = TRUE)
    paste(sprintf("%s (x%d)", names(tab), as.integer(tab)), collapse = "; ")
  }

  # Fetch a set of part indices concurrently, streaming each body straight to
  # its `partFiles[j]` (`data = <file>` => never held in memory). curl's
  # new_pool() defaults to host_con = 6 (max concurrent connections per host),
  # which would silently cap parallelism regardless of `n`; raise it to the
  # number of parts being fetched so all requested streams run at once. The
  # low-level multi pool has no built-in progress bar (unlike
  # curl::multi_download, which can't set per-part Range headers), so when
  # asked we poll in short slices and report the on-disk aggregate.
  fetchParts <- function(idx, showProgress) {
    # Cap the number of *simultaneous* connections. The file is still split into
    # many small parts (so a single drop costs only one cheap re-fetch), but
    # opening all of them at once (up to `reproducible.parallel.streams`, e.g. 48
    # TLS handshakes in a burst) is rejected by some stacks -- notably Windows --
    # failing most parts at connection time. curl's pool runs at most `maxCon`
    # concurrently and queues the rest. See .parallelMaxConnections().
    maxCon <- min(.parallelMaxConnections(), length(idx))
    pool <- curl::new_pool(total_con = maxCon, host_con = maxCon)
    for (i in idx) {
      h <- curl::new_handle(url = url)
      curl::handle_setheaders(h, Range = sprintf("bytes=%.0f-%.0f", lo[i], hi[i]))
      curl::handle_setopt(h,
        # Per-connection establishment timeout (seconds). This is NOT the overall
        # download timeout (`reproducible.timeout`, which can be hours): it is a
        # short, dedicated cap so a stalled handshake fails its own part quickly
        # and gets retried, rather than hanging.
        connecttimeout = as.integer(getOption("reproducible.parallel.connecttimeout", 30L))[1],
        useragent = getOption("reproducible.useragent")
      )
      local({
        j <- i
        curl::multi_add(
          handle = h,
          # 206 = Partial Content (ranged); 200 = server ignored Range (whole file)
          done = function(res) {
            okPart[j] <<- isTRUE(res$status_code %in% c(200L, 206L))
            if (!okPart[j]) failMsg[j] <<- paste0("HTTP status ", res$status_code)
          },
          fail = function(str) {
            okPart[j] <<- FALSE
            failMsg[j] <<- str
          },
          data = partFiles[j],
          pool = pool
        )
      })
    }
    if (isTRUE(showProgress)) {
      startTime <- Sys.time()
      repeat {
        st <- curl::multi_run(timeout = 0.5, poll = FALSE, pool = pool)
        done <- sum(file.size(partFiles), na.rm = TRUE)
        doneOS <- structure(done, class = "object_size")
        elapsed <- as.numeric(difftime(Sys.time(), startTime, units = "secs"))
        # ETA from the average rate so far (bytes/sec); blank until there is signal
        eta <- if (done > 0 && elapsed > 0) elapsed * (size - done) / done else NA_real_
        cat(sprintf("\r  %s of %s via %d concurrent ranged streams | elapsed time: %s | estimated time left: %s        ",
                    format(doneOS, units = "auto"), format(totOS, units = "auto"), maxCon,
                    .formatDuration(elapsed), .formatDuration(eta)))
        utils::flush.console()
        if (st$pending == 0) break
      }
      cat("\n")
    } else {
      curl::multi_run(pool = pool)
    }
  }

  # Parts that are missing, short, or errored -- candidates for a retry.
  badParts <- function() {
    sz <- file.size(partFiles)
    which(!okPart | is.na(sz) | sz != expected)
  }

  # Fetch all parts, then RETRY ONLY the failed/short parts a few times before
  # giving up. A single dropped connection (common with many parallel streams
  # on a long transfer) thus costs one part re-fetch (~size/n bytes), not a full
  # single-stream re-download of the whole file.
  showProgress <- verbose > 0 && interactive()
  todo <- seq_len(nParts)
  maxAttempts <- 3L
  # If the FIRST concurrent attempt completes fewer than this fraction of parts,
  # the (mirror) server is not honouring the requested concurrency -- e.g. it
  # caps connections per IP, so most parts stall with 0 bytes and burn the
  # connect timeout. Retrying is then futile and slow, so bail out immediately
  # and let the caller fall back to a single stream.
  minConcurrentFrac <- getOption("reproducible.parallel.minConcurrentFrac", 0.25)
  for (attempt in seq_len(maxAttempts)) {
    unlink(partFiles[todo]) # clear any partial bytes before (re)fetching
    okPart[todo] <- FALSE
    fetchParts(todo, showProgress = isTRUE(showProgress) && attempt == 1L)
    todo <- badParts()
    if (!length(todo)) break
    if (attempt == 1L && (nParts - length(todo)) < ceiling(nParts * minConcurrentFrac)) {
      messagePreProcess("Only ", nParts - length(todo), " of ", nParts,
                        " parts completed concurrently (reason(s): ", reasonSummary(todo),
                        "); the server appears to limit concurrent connections. ",
                        "Falling back to single stream.", verbose = verbose)
      return(FALSE)
    }
    if (attempt < maxAttempts) {
      messagePreProcess("Retrying ", length(todo), " incomplete download part(s) (attempt ",
                        attempt + 1L, " of ", maxAttempts, "); reason(s): ",
                        reasonSummary(todo), " ...", verbose = verbose)
    }
  }
  if (length(todo)) { # a part still won't complete -> let caller fall back
    messagePreProcess(length(todo), " of ", nParts, " parts still failed after ",
                      maxAttempts, " attempts; reason(s): ", reasonSummary(todo),
                      ". Falling back to single stream.", verbose = verbose)
    return(FALSE)
  }

  # Assemble in order via file.append (streams bytes, no in-R copy), deleting
  # each part as soon as it has been appended. As destFile grows the parts
  # shrink, so the transient temp-space peak stays ~= the final file size
  # (rather than ~2x it, which would matter for multi-GB files split many ways).
  if (file.exists(destFile)) unlink(destFile)
  if (!file.create(destFile)) {
    return(FALSE)
  }
  for (pf in partFiles) {
    if (!isTRUE(file.append(destFile, pf))) {
      unlink(destFile)
      return(FALSE)
    }
    unlink(pf) # free this part's bytes before appending the next
  }
  if (isTRUE(file.size(destFile) != size)) {
    unlink(destFile)
    return(FALSE)
  }
  messagePreProcess("Download of ", destFile, " complete (", nParts,
                    " parallel ranged streams)", verbose = verbose)
  TRUE
}

# Read a url as text lines, using the same curl handle the directory listing
# needs. Factored out so `.dirListingUrls()` has one source of input whether the
# caller is walking a directory url or looking beside a file url.
.readUrlLines <- function(url) {
  h <- curl::new_handle()
  curl::handle_setopt(h, ftp_use_epsv = TRUE, dirlistonly = TRUE)
  con <- curl::curl(url = url, "r", handle = h)
  on.exit(try(close(con), silent = TRUE), add = TRUE)
  readLines(con, warn = FALSE)
}

# Which of `nms` are "similar" to `base` -- the same file, in the sense that
# matters to GIS formats. Two conventions, and neither implies the other:
#   * the extension is replaced  -- luxSmall.shp -> luxSmall.dbf, x.tif -> x.tfw
#   * a suffix is appended       -- x.tif -> x.tif.aux.xml
# Deliberately NOT a prefix match on the stem: that makes `species.csv` claim
# `speciesEcoregion.csv` and `speciesLayers.tif`, which are different data.
.similarTo <- function(nms, base) {
  startsWith(nms, paste0(base, ".")) | filePathSansExt(nms) %in% filePathSansExt(base)
}

# Which files of a Google Drive folder url to fetch (a logical over `nms`, the folder's file
# names). An `archive` in the folder is fetched alone. A `targetFile` comes with its companions as
# `alsoExtract` says for a url (see ?prepInputs): NULL or "similar", the files sharing its name
# without the extension; NA or "none", it alone; "all", the whole folder; other values, those
# files, each also tried as a regular expression. With neither, the whole folder, or the files
# `alsoExtract` matches. A folder can hold many large files unrelated to the one asked for.
.gdriveFolderKeep <- function(nms, archive = NULL, targetFile = NULL, alsoExtract = NULL) {
  if (length(archive) && any(nms %in% basename2(archive)))
    return(nms %in% basename2(archive))
  everything <- rep(TRUE, length(nms))
  matching <- function(ae) seq_along(nms) %in% unlist(lapply(ae, grep, x = nms))
  if (!length(targetFile)) {
    ae <- alsoExtract[!is.na(alsoExtract)]
    if (!length(ae) || identical(ae, "all")) return(everything)
    return(matching(ae))
  }
  target <- basename2(targetFile)
  if (!length(alsoExtract) || identical(alsoExtract[1], "similar"))
    return(.similarTo(nms, target))
  if (anyNA(alsoExtract) || identical(alsoExtract[1], "none"))
    return(nms %in% target)
  if (identical(alsoExtract[1], "all"))
    return(everything)
  nms %in% c(target, basename2(alsoExtract)) | matching(alsoExtract)
}

# The files in a Google Drive folder. googledrive::drive_ls() lists a folder on a shared drive
# through that drive, which fails ("Shared drive not found") for an account that can open the
# folder but is not a member of the drive. A search of every drive the account can see then
# finds the folder's files; if that fails too, drive_ls()'s error is the one raised.
# The one place a folder is listed (.gdriveMetadataOnline(), listGoogleDriveFolder()); `shared_drive`
# is passed to drive_ls().
.gdriveLsFolder <- function(url, shared_drive = NULL) {
  id <- googledrive::as_id(url)
  tryCatch(.gdriveRetry(googledrive::drive_ls(id, shared_drive = shared_drive)), error = function(e) {
    found <- tryCatch(
      .gdriveRetry(googledrive::drive_find(q = sprintf("'%s' in parents", id), corpus = "allDrives")),
      error = function(e2) NULL
    )
    if (is.null(found)) stop(e)
    found
  })
}

# GitHub cannot list a directory in any form a link parser can read: the file
# browser at github.com/OWNER/REPO/tree/... is a React app whose markup holds no
# usable hrefs, and raw.githubusercontent 404s on a directory outright. Its
# content is enumerable through the jsDelivr CDN, though, so translate a raw url
# into that view *for listing only*. The names that come back are then used
# against the caller's own url, so files are still fetched from the host they
# asked for -- jsDelivr is consulted as an index, never substituted as a source.
#
# Returns `url` unchanged when it is not a GitHub raw url.
.listableParent <- function(url) {
  pats <- c(
    "^https?://(?:www[.])?github[.]com/([^/]+)/([^/]+)/raw/(?:refs/(?:heads|tags)/)?([^/]+)/(.*)$",
    "^https?://raw[.]githubusercontent[.]com/([^/]+)/([^/]+)/(?:refs/(?:heads|tags)/)?([^/]+)/(.*)$"
  )
  base <- getOption("reproducible.githubListingBase", "")
  if (!length(base) || !nzchar(base)) return(url) # opted out: never contact it
  for (pat in pats) {
    m <- regmatches(url, regexec(pat, url))[[1]]
    if (length(m) == 5L)
      return(paste0(base, m[2], "/", m[3], "@", m[4], "/", m[5]))
  }
  url
}

# Does this url exist? A HEAD costs no body, and unlike `urlExists()` (which
# reads a line of the response) it is safe on binary sidecars such as `.ovr`.
# A status below 400 is not enough: some hosts answer a missing file with a
# redirect to an HTML "not found" page that itself answers 200 (NFIS sends every
# missing file to nfis.org/notfound_bi.html). An HTML answer for a name that is
# not an HTML file is such a page, not the file asked for.
.urlHeadOK <- function(url) {
  isTRUE(tryCatch({
    resp <- httr2::request(url) |>
      httr2::req_method("HEAD") |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform()
    ok <- httr2::resp_status(resp) < 400L
    if (ok && !tolower(fileExt(sub("[?#].*$", "", url))) %in% c("htm", "html")) {
      type <- httr2::resp_header(resp, "content-type", default = "")
      ok <- !grepl("^[[:space:]]*text/html", tolower(type))
    }
    ok
  }, error = function(e) FALSE))
}

# Is this url a directory? A trailing slash already answered "yes" before we get
# here, so these are the urls that look like they might be one.
#
# Signals, cheapest first:
#   1. a file extension on the last segment -> a file, decided offline;
#   2. a redirect to this same url plus "/" -- what Apache and nginx answer for
#      a directory requested without one, and the closest thing to a standard
#      signal there is;
#   3. whether the listing can actually be read. This is the only definitive
#      test: a server that will not enumerate is one we cannot treat as a
#      directory regardless of what it is.
# Memoised per session: `preProcess()` asks the same question at several stages
# and each miss would otherwise cost a request. (Deliberately not `Cache()`d --
# this is called from a low-level predicate, and `Cache()` would digest its way
# back through the same call stack.)
.remoteDirProbe <- function(url, verbose = getOption("reproducible.verbose", 1)) {
  if (is.null(.pkgEnv$.remoteDirProbe)) .pkgEnv$.remoteDirProbe <- new.env(parent = emptyenv())
  memo <- .pkgEnv$.remoteDirProbe
  key <- paste0("u", url)
  if (!is.null(memo[[key]])) return(memo[[key]])

  ans <- FALSE
  lastSeg <- basename2(sub("[?#].*$", "", url))
  hasExt <- nzchar(fileExt(lastSeg))
  if (!hasExt && .requireNamespace("curl") && .requireNamespace("httr2")) {
    withSlash <- paste0(url, "/")
    loc <- tryCatch({
      resp <- httr2::request(url) |>
        httr2::req_method("HEAD") |>
        httr2::req_options(followlocation = FALSE) |>
        httr2::req_error(is_error = function(resp) FALSE) |>
        httr2::req_perform()
      httr2::resp_header(resp, "location")
    }, error = function(e) NULL)
    ans <- isTRUE(!is.null(loc) && sub("/$", "", loc) == sub("/$", "", url) && grepl("/$", loc))
    if (!ans) {
      # Nothing conclusive from the redirect; the listing itself is the arbiter.
      # A 404 here is an ordinary outcome of a guess, not something to report.
      ans <- isTRUE(suppressWarnings(tryCatch(
        length(.dirListingUrls(.readUrlLines(withSlash), withSlash)) > 0L,
        error = function(e) FALSE)))
    }
    if (ans)
      messagePreProcess("url has no trailing slash but the server lists it as a directory: ",
                        url, verbose = verbose, verboseLevel = 2)
  }
  memo[[key]] <- ans
  ans
}

# The files sitting beside `url` that belong with `targetFile` -- a raster's
# `.aux.xml`, a shapefile's `.dbf`/`.shx`/`.prj`. `alsoExtract = "similar"` has
# always meant this, but it was only ever implemented for archives, so on a
# plain file url it was accepted and silently dropped (#559).
#
# Two ways to learn the names, and neither works everywhere:
#   1. list the parent directory -- exact, since it returns the real filenames,
#      so it covers both the appending convention (`x.tif.aux.xml`) and the
#      replacing one (`x.tfw`) without being told about either;
#   2. failing that -- GitHub's raw urls cannot be listed, and they are common
#      here -- probe the conventional companion names directly.
# Returns urls named by file name, never including the target itself.
.remoteSiblings <- function(url, targetFile, alsoExtract,
                            verbose = getOption("reproducible.verbose", 1)) {
  none <- stats::setNames(character(), character())
  # "similar" is the default beside a file url. Unlike an archive -- where an
  #   unspecified `alsoExtract` means "extract everything", because the archive
  #   bounds what "everything" is -- a url has no such bound, so the useful
  #   reading of "unspecified" here is the target and whatever belongs with it.
  #   `NA` still means the target alone, and an explicit vector still means
  #   exactly those files.
  similar <- length(alsoExtract) == 0 ||
    (length(alsoExtract) == 1 && is.character(alsoExtract) &&
       isTRUE(grepl("^sim", alsoExtract)))
  if (!similar) return(none)
  if (!(.requireNamespace("curl") && .requireNamespace("httr2"))) return(none)
  base <- if (length(targetFile) && isTRUE(nzchar(targetFile[1]))) {
    basename2(targetFile[1])
  } else {
    basename2(url)
  }
  stem <- filePathSansExt(base)
  if (!nzchar(stem)) return(none)
  # The url is an archive and the target is a file inside it: the target's
  #   companions come out of the archive too, which is what "similar" already
  #   means for an archive. Asking the server for them beside the archive asks
  #   for files it never had, and a host that answers a missing file with a
  #   "not found" page then has that page saved as the target's sidecars.
  urlFile <- basename2(sub("[?#].*$", "", url))
  if (!is.null(.isArchive(urlFile)) && !identical(urlFile, base)) return(none)
  parent <- sub("[^/]+$", "", url)
  if (!nzchar(parent) || identical(parent, url)) return(none)
  # Nothing to look for, so do not spend a request looking. This is a deny-list
  #   rather than an allow-list on purpose: a format missing from it is still
  #   searched, and the cost of that mistake is latency, not a lost file.
  if (tolower(fileExt(base)) %in% tolower(getOption("reproducible.sidecarProbeSkip", character())))
    return(none)

  listFrom <- .listableParent(parent)
  if (!identical(listFrom, parent)) {
    # A request to a host the caller did not name. Say so, and record it: the
    #   url log is the provenance record of what this session touched, and an
    #   access that does not appear in it is exactly the kind of thing the log
    #   exists to make visible.
    messagePreProcess("listing ", parent, " via ", listFrom, verbose = verbose,
                      verboseLevel = 2)
    .logUrlAccess("prepInputs (directory index)", url = listFrom)
  }
  found <- suppressWarnings(tryCatch(.dirListingUrls(.readUrlLines(listFrom), listFrom),
                                     error = function(e) none))
  found <- found[.similarTo(names(found), base)]
  # Siblings live in `parent` by definition, so re-base the names there. A no-op
  #   when nothing was translated; when something was, it keeps the download on
  #   the caller's host rather than the index we borrowed.
  if (length(found)) found <- stats::setNames(paste0(parent, names(found)), names(found))

  if (!length(found)) {
    # The parent will not enumerate, so the only way left is to ask for
    #   companions by name. That means a list of names, and a list of names is
    #   always incomplete -- so it is a deny-list that decides whether to spend
    #   the requests, not an allow-list that decides whether a format is
    #   eligible. Getting the deny-list wrong costs a few HEADs; getting an
    #   allow-list wrong loses data silently, which is the bug being fixed here.
    #   Both lists are options, so neither needs a release to correct.
    cands <- getOption("reproducible.sidecarCandidates", list())
    # `.aux.xml`/`.ovr` append to the whole file name; `.tfw`/`.prj` replace the
    #   extension. Both forms exist and neither implies the other.
    cand <- unique(c(paste0(base, cands$append), paste0(stem, cands$replace)))
    if (identical(tolower(fileExt(base)), "shp"))
      cand <- unique(c(cand, paste0(stem, cands$shp)))
    cand <- setdiff(cand, base)
    if (!length(cand)) return(none)
    ok <- vapply(paste0(parent, cand), .urlHeadOK, logical(1), USE.NAMES = FALSE)
    found <- stats::setNames(paste0(parent, cand)[ok], cand[ok])
  }
  found <- found[names(found) != base]
  # A companion is something needed to read `targetFile` -- a `.tfw`, `.prj`,
  #   `.aux.xml`. An archive sitting beside a plain file is different data that
  #   happens to share the stem (`rasterTest.tif` next to `rasterTest.zip`), and
  #   once fetched it is handed down the pipeline as an archive to extract from,
  #   which is where LandR's CI died. Keep archive siblings only when the target
  #   itself is an archive.
  if (is.null(.isArchive(base))) {
    arch <- .isArchive(names(found))
    if (length(arch)) found <- found[!names(found) %in% arch]
  }
  if (length(found)) {
    messagePreProcess("alsoExtract = 'similar': also fetching ",
                      paste(names(found), collapse = ", "), verbose = verbose)
    for (sibUrl in unname(found)) .logUrlAccess("prepInputs (similar)", url = sibUrl)
  }
  found
}

# Extract the downloadable files from an HTML directory listing.
#
# Every server renders an index differently: Apache `mod_autoindex` (a table,
# usually with `?C=N;O=D` sort links and a parent link), nginx `autoindex` (bare
# `<a>` lines whose markup starts at column 1), a CDN such as jsDelivr
# (root-absolute hrefs). Matching one server's layout -- which is what this used
# to do, and only Apache's -- misses the rest, so instead take every `href` and
# keep the ones that resolve to a file inside this directory. That single rule
# also drops the parent link, sort links and subdirectories without naming them.
#
# `url` is the directory. Returns absolute urls, named by file name.
.dirListingUrls <- function(txt, url) {
  if (!grepl("/$", url)) url <- paste0(url, "/")
  one <- paste(txt, collapse = "\n")
  m <- gregexpr("href[[:space:]]*=[[:space:]]*[\"'][^\"']*[\"']", one, ignore.case = TRUE)
  hrefs <- regmatches(one, m)[[1]]
  hrefs <- trimws(sub("^[^\"']*[\"'](.*)[\"']$", "\\1", hrefs))
  # `?...` sort/query links, `#...` anchors, `..` the parent
  hrefs <- hrefs[nzchar(hrefs) & !grepl("^[#?]", hrefs) & !grepl("^[.][.]?/?$", hrefs)]
  origin <- sub("^([a-z][a-z0-9+.-]*://[^/]+).*$", "\\1", url)
  scheme <- sub("^([a-z][a-z0-9+.-]*:).*$", "\\1", url)
  full <- ifelse(grepl("^[a-z][a-z0-9+.-]*://", hrefs), hrefs,
          ifelse(grepl("^//", hrefs), paste0(scheme, hrefs),
          ifelse(grepl("^/", hrefs), paste0(origin, hrefs), paste0(url, hrefs))))
  full <- full[startsWith(full, url)] # a file in THIS directory, not elsewhere
  full <- full[!grepl("/$", full)]    # a file, not a subdirectory
  full <- unique(full)
  stats::setNames(full, basename2(full))
}

#' Download a remote file
#'
#' @inheritParams prepInputs
#' @inheritParams preProcess
#' @param needChecksums Logical indicating whether to generate checksums. ## TODO: add overwrite arg to the function?
#' @param messSkipDownload The character string text to pass to messaging if download skipped
#' @param checkSums TODO
#' @param fileToDownload TODO
#' @param overwrite Passed to `googledrive::drive_download()`, which writes into a temporary
#'   directory; it does not decide what is downloaded. A downloaded file always replaces an
#'   existing file of the same name, because it is only downloaded when that file is missing
#'   or fails its checksum.
#' @param purge `7` fetches every file of a Google Drive folder `url` again; see [prepInputs()].
#' @inheritParams loadFromCache
#' @inheritParams prepInputs
#' @inheritParams preProcess
#'
downloadRemote <- function(url, archive, targetFile, checkSums, dlFun = NULL,
                           fileToDownload, messSkipDownload,
                           destinationPath, overwrite, needChecksums, .tempPath, preDigest,
                           alsoExtract = "similar", purge = FALSE,
                           verbose = getOption("reproducible.verbose", 1), .callingEnv = parent.frame(),
                           ...) {
  dots <- list(...)
  # if (is.null(dots$.callingEnv)) {
  #   .callingEnv <- parent.frame()
  # } else {
  #   .callingEnv <- dots$.callingEnv
  #   dots$.callingEnv <- NULL
  # }

  noTargetFile <- is.null(targetFile) || length(targetFile) == 0
  if (missing(.tempPath)) {
    .tempPath <- .downloadStagingDir(destinationPath)
    on.exit(
      {
        unlink(.tempPath, recursive = TRUE)
      },
      add = TRUE
    )
  }

  if (!is.null(url) || !is.null(dlFun)) { # if no url, no download
    # if (!is.null(fileToDownload)  ) { # don't need to download because no url --- but need a case
    if (!isTRUE(tryCatch(is.na(fileToDownload), warning = function(x) FALSE))) {
      messagePreProcess("...downloading...", verbose = verbose)

      ## NA means archive already in hand
      out <- NULL

      if (!is.null(dlFun)) {
        dlFunName <- dlFun
        dlFunPoss <- try(.extractFunction(dlFun, envir = list2env(list(...))), silent = TRUE)
        if (is(dlFunPoss, "try-error"))
          dlFunPoss <- get0(dlFun, envir = .callingEnv)
        dlFun <- dlFunPoss
        fun <- if (is(dlFun, "call")) {
          CacheMatchedCall <- match.call(call = dlFun)
          .fnCleanup(dlFun, callingFun = "downloadRemote", CacheMatchedCall = CacheMatchedCall)
        } else {
          NULL
        }
        forms <- .argsToRemove
        overlappingForms <- fun$formalArgs[fun$formalArgs %in% forms]
        overlappingForms <- grep("\\.\\.\\.", overlappingForms, invert = TRUE, value = TRUE)

        # remove arguments that are in .argsToRemove, i.e., the sequence
        args <- if (length(overlappingForms)) {
          append(list(...), mget(overlappingForms))
        } else {
          list(...)
        }
        args <- args[!names(args) %in% forms]
        if (noTargetFile) {
          # Must mirror the `recursive = TRUE` snapshot below; otherwise files
          # that were already in subdirectories of destinationPath (e.g. files
          # extracted there by an earlier prepInputs() call into the same
          # `reproducible.inputPaths` stash) are absent from the "before" set
          # and the setdiff() at the post-dlFun snapshot incorrectly classifies
          # them as newly created. They then propagate as `downloadResults$destFile`
          # and trip "already exists at <stash path>" in the desiredPath check.
          fileInfo <- file.info(dir(destinationPath, recursive = TRUE,
                                    full.names = TRUE))
        }

        if (is.call(dlFun)) {
          # `targetFile` and `destinationPath` as prepInputs is using them (the shared store when
          #   `reproducible.destinationPathShared` is set), then `...`; other names resolve
          #   from `.callingEnv` by normal lexical scoping
          env0 <- new.env(parent = .callingEnv)
          env0$targetFile <- targetFile
          env0$destinationPath <- destinationPath
          list2env(list(...), env0)
          out <- try(eval(dlFun, envir = env0), silent = TRUE)
          # on any failure, search the calling frames as before
          if (is(out, "try-error")) {
            sfs <- sys.frames()
            for (i in seq_along(sfs)) {
              env1 <- new.env(parent = sys.frame(-i))
              list2env(args, env1)
              out <- try(eval(dlFun, envir = env1), silent = TRUE)
              if (is.function(out)) { # in the previous "call", it may have just returned an unevaluated function
                dlFun <- out
              }
              if (!is(out, "try-error")) {
                break
              }
            }
          }
        }

        if (!is.call(dlFun) && !is.null(dlFun)) {
          out <- runDlFun(args, dlFun)
          # argsOrig <- args
          # formsDlFun <- formalArgs(dlFun)
          # argsKeep <- intersect(formsDlFun, names(args))
          # args <- args[argsKeep]
          # for (iii in 1:2) {
          #   out <- try(do.call(dlFun, args = args), silent = TRUE)
          #   if (!is(out, "try-error")) {
          #     break
          #   }
          #   args <- argsOrig
          # }

        }

        if (is(out, "try-error")) {
          # never save the error object as if it were the downloaded file
          stop("dlFun '", substr(deparse1(dlFunName), 1, 60), "' failed for targetFile '",
               paste(targetFile, collapse = ", "), "': ", sub("^Error in [^:]*: |^Error : ", "", out))
        }
        needSave <- !is.null(out) # TRUE
        if (noTargetFile) {
          # recursive gets rid of directories
          fileInfoAfter <- file.info(dir(destinationPath, recursive = TRUE, full.names = TRUE))
          possibleTargetFile <- setdiff(rownames(fileInfoAfter), rownames(fileInfo))

          possibleTargetFile <- makeAbsolute(possibleTargetFile, destinationPath)

          if (length(possibleTargetFile)) {
            destFile <- targetFile <- possibleTargetFile
            needSave <- FALSE
          } else {
            destFile <- normPath(file.path(destinationPath, basename(tempfile(fileext = ".rds"))))
          }
        } else {
          destFile <- makeAbsolute(targetFile, destinationPath)
          # destFile <- normPath(file.path(destinationPath, targetFile))
        }

        # some functions will load the object, not just download them, since we may not know
        #   where the function actually downloaded the file, we save it as an RDS file
        if (needSave) {
          if (!file.exists(destFile)) {
            out2 <- .wrap(out, preDigest = preDigest)
            saveViaTemp(out2, destFile, writer = saveRDS)
          }
        }
        downloadResults <- list(out = out, destFile = normPath(destFile), needChecksums = 2)
      }

      if (is.null(out) && !is.null(url)) { # if url is NULL and out is NULL; means dlFun did all the work
        isGID <- isGoogleDriveURL(url) || isGoogleID(url)
        if (any(isGID, grepl("d.+.google.com", url))) {
          if (!requireNamespace("googledrive", quietly = TRUE)) {
            stop(.message$RequireNamespaceFn("googledrive", "to use google drive files"))
          }

          teamDrive <- getTeamDrive(dots)

          # If the folder is in the `reproducible.urlRemap` manifest as a
          # directory remap, enumerate its files from the public bucket listing
          # (no googledrive auth) instead of drive_ls(); each file then carries
          # its own mirror URL, downloaded directly below. This is checked first
          # (and short-circuits) so a manifest-listed folder is recognised as a
          # directory WITHOUT auth -- `isGoogleDriveDirectory()` on a bare folder
          # id otherwise calls drive_get(), which needs a token.
          dirListUrl <- .driveDirRemap(url)
          fromMirror <- !is.na(dirListUrl)
          if (fromMirror || isGoogleDriveDirectory(url)) {
            if (fromMirror) {
              bf <- .mirrorDirFiles(url, dirListUrl, verbose = verbose)
              drive_files <- data.frame(name = bf$name, id = bf$url,
                                        stringsAsFactors = FALSE)
            } else {
              drive_files <- .gdriveLsFolder(url)
            }
            drive_files <- drive_files[.gdriveFolderKeep(drive_files$name, archive, targetFile, alsoExtract), ,
                                       drop = FALSE]

            ## Which files of the folder to fetch follows the rules for a single file: one
            ## already in destinationPath whose CHECKSUMS.txt row matches is kept; one that is
            ## missing, or does not match, is fetched and replaces the local copy. This used to
            ## go by file name alone, with `overwrite` as the switch to fetch again. purge = 7
            ## fetches them all.
            refetchAll <- isTRUE(as.integer(purge) == 7L)
            keep <- rep(FALSE, NROW(drive_files))
            present <- drive_files$name %in% dir(destinationPath)
            csf <- identifyCHECKSUMStxtFile(destinationPath)
            if (!refetchAll && any(present) && file.exists(csf)) {
              cs <- Checksums(path = destinationPath, write = FALSE, checksumFile = csf,
                              files = drive_files$name[present], verbose = verbose - 1)
              keep <- drive_files$name %in% cs$expectedFile[cs$result %in% "OK"]
            }
            if (any(keep)) {
              messagePreProcess("Keeping file(s) already in destinationPath that match CHECKSUMS.txt:\n",
                                paste0(drive_files$name[keep], collapse = "\n"), verbose = verbose)
              filenamesAlreadyHave <- makeAbsolute(drive_files$name[keep], destinationPath)
              drive_files <- drive_files[!keep, , drop = FALSE]
            }

            ids <- drive_files$id
            downloadResults <- lapply(ids, function(ids) {
              if (isTRUE(fromMirror)) {
                # `ids` is the file's public mirror URL; fetch over plain HTTPS
                # (no Drive token). dlGeneric() returns only destFile, so add the
                # needChecksums field to match the dlGoogle() result shape.
                res <- dlGeneric(url = ids, destinationPath = .tempPath,
                                 applyRemap = FALSE, verbose = verbose)
                list(destFile = res$destFile, needChecksums = needChecksums)
              } else {
                dlGoogle(
                  url = ids, archive = archive, # targetFile = targetFile,
                  checkSums = checkSums, messSkipDownload = messSkipDownload, destinationPath = .tempPath,
                  overwrite = overwrite, needChecksums = needChecksums, verbose = verbose,
                  team_drive = teamDrive, ...
                )
              }
            })
            if (length(downloadResults)) {
              downloadResults <- list(destFile = vapply(downloadResults, function(x) x$destFile, FUN.VALUE = character(1)),
                                      needChecksums = max(vapply(downloadResults, function(x) x$needChecksums, FUN.VALUE = numeric(1))))
            } else {
              downloadResults <- list(destFile = character(), needChecksums = 0)
            }
            if (refetchAll && NROW(drive_files)) {
              ## Everything is downloaded, so the fresh copies replace those in destinationPath
              ## below. Drop the old rows so the fresh copies are recorded rather than rejected.
              ## The stash copies are replaced too, so none is reused -- but not unlinked first:
              ## other processes read them, and a path must not go missing while they do.
              ## The folder's stash is the folder's own directory in the shared folder, keyed by the
              ## folder url as for a file (#725); a flat copy at the root may be another folder's.
              sharedDirs <- .sharedDirsFor(.sharedPathFor(destinationPath), archive, url)
              for (csfi in unique(identifyCHECKSUMStxtFile(c(destinationPath, sharedDirs))))
                if (file.exists(csfi)) .removeChecksumsRows(csfi, drive_files$name)
              if (!is.null(sharedDirs)) {
                stashed <- file.path(sharedDirs, drive_files$name)
                stashToReplace <- stashed[normPath(stashed) != normPath(file.path(destinationPath, drive_files$name)) &
                                            file.exists(stashed)]
              }
            }

          } else {
            downloadResults <- dlGoogle(
              url = url, archive = archive, targetFile = targetFile,
              checkSums = checkSums, messSkipDownload = messSkipDownload, destinationPath = .tempPath,
              overwrite = overwrite, needChecksums = needChecksums, verbose = verbose,
              team_drive = teamDrive, ...
            )
          }
        } else if (isTRUE(grepl("dl.dropbox.com", url))) {
          stop("Dropbox downloading is currently not supported")
        } else if (isTRUE(grepl("onedrive.live.com", url))) {
          stop("Onedrive downloading is currently not supported")
        } else {
          if (isTRUE(isDirectory(url, mustExist = FALSE, probe = TRUE, verbose = verbose))) { # a folder
            if (.requireNamespace("httr") && .requireNamespace("curl")) {
              folderUrl <- url # the key of the folder's stash, as preProcess() sees it (#725)
              if (!grepl("/$", url)) url <- paste0(url, "/")
              dirListing <- .dirListingUrls(.readUrlLines(url), url)
              filenames <- names(dirListing)
              # The files in a directory usually belong to one object -- a shapefile's
              #   .shp/.dbf/.prj/..., a raster and its sidecars -- so "similar" is the
              #   default here; taking the whole directory is too much.
              if (!(length(alsoExtract) && all(nzchar(alsoExtract)))) alsoExtract <- "similar"
              # `.guessAtFile()` returns NULL for a directory url because the file
              #   names do not exist as information until the listing above. They do
              #   now, so the target can be picked from them.
              targetInDir <- if (length(targetFile) && all(nzchar(targetFile))) {
                basename2(targetFile)
              } else {
                basename2(.guessAtTargetAndFun(
                  NULL, destinationPath, filesExtracted = filenames, fun = NULL,
                  verbose = verbose, messageGuessing = FALSE
                )$targetFilePath)
              }
              keep <- if (grepl("^sim", alsoExtract[1])) {
                .similarTo(filenames, targetInDir)
              } else if (grepl("none", alsoExtract[1])) {
                filenames %in% targetInDir
              } else {
                grepl(paste(alsoExtract, collapse = "|"), filenames)
              }
              dirListing <- dirListing[keep]
              filenames <- names(dirListing)
              # now that we have filenames; need to checksum
              urls <- unname(dirListing)

              checkSums <- runChecksums(destinationPath, checkSumFilePath = destinationPath, filenames, verbose,
                                      url = folderUrl)
              checkSums <- checkSums$checkSums[expectedFile %in% filenames]
              checkSums <- checkSums[data.table(expectedFile = basename2(filenames)), on = "expectedFile"]
              missingNeededFiles <- missingFiles(filenames, checkSums, destinationPath)
              stillNeed <- !checkSums$result %in% "OK"

              downloadResults <- list(destFile = character())
              if (missingNeededFiles) {
                stillNeedFile <- match(basename2(urls), checkSums$expectedFile[stillNeed])
                messagePrepInputs("url was supplied as a directory; downloading\n",
                                         paste(urls[stillNeed], collapse = "\n"),
                                  verbose = verbose)

                downloadResults <- vapply(urls[stillNeedFile], function(url)
                  dlGeneric(url, destinationPath = .tempPath, verbose = verbose) |> unlist(),
                  FUN.VALUE = character(1))
                # named list of local filenames; named with urls
                downloadResults <- list(destFile = downloadResults)
              }
              if (any(!stillNeed)) {
                filenamesAlreadyHave <- makeAbsolute(checkSums$expectedFile[stillNeed %in% FALSE], destinationPath)
                alreadyHave <- match(checkSums$expectedFile[stillNeed %in% FALSE], basename2(urls))
                names(filenamesAlreadyHave) <-  urls[alreadyHave]
                # downloadResults$destFile <- c(downloadResults$destFile, filenamesAlreadyHave)
              }

            } else {
              stop("url is a directory; need to install.packages(c('httr', 'curl'))")
            }
          } else {

            downloadResults <- dlGeneric(url = url, destinationPath = .tempPath, verbose = verbose)
            # `alsoExtract = "similar"` beside a plain file url: which files
            #   belong with this one is not knowable from the url, so ask the
            #   server what sits next to it.
            sibs <- .remoteSiblings(url, targetFile = targetFile,
                                    alsoExtract = alsoExtract, verbose = verbose)
            if (length(sibs)) {
              extra <- unlist(lapply(sibs, function(sibUrl)
                tryCatch(dlGeneric(sibUrl, destinationPath = .tempPath,
                                   verbose = verbose)$destFile,
                         error = function(e) NULL)))
              downloadResults$destFile <- unique(c(downloadResults$destFile, extra))
            }
          }
          downloadResults$needChecksums <- needChecksums
        }
      }
      # if destinationPath is tempdir, then don't copy and remove

      testFTD <- length(fileToDownload) > 0
      if (isTRUE(testFTD)) testFTD <- isTRUE(all(!downloadResults$destFile %in% fileToDownload))

      # Don't use .tempPath directly because of non-google approaches too

      if (!(identical(
        unique(dirname(normPath(downloadResults$destFile))),
        normPath(as.character(destinationPath))
      )) || testFTD) {
        # basename2 is OK because the destFile will be flat; it is just archive extraction that needs to allow nesting
        desiredPath <- makeAbsolute(basename2(downloadResults$destFile), destinationPath)
        ## An existing file at desiredPath is replaced. downloadFile() only downloads when the
        ## CHECKSUMS.txt check finds the local copy missing or not matching (missingFiles()),
        ## so a file already here is stale or damaged and the fresh download must take its
        ## place. This used to stop unless `overwrite = TRUE`, which prepInputs() took from its
        ## `writeTo` argument: a damaged local file could not be repaired by re-running.

        # Try hard link first -- the only type that R deeply recognizes
        # if that fails, fall back to copying the file.
        # NOTE: never use symlink because the original will be deleted.
        result <- hardLinkOrCopy(downloadResults$destFile, desiredPath, verbose = verbose - 3)

        # result <- suppressWarningsSpecific(
        #   file.link(downloadResults$destFile, desiredPath),
        #   falseWarnings = "already exists|Invalid cross-device")
        # # result <- suppressWarnings(
        # #   file.link(downloadResults$destFile, desiredPath)
        # # )
        #
        # if (isFALSE(result)) {
        #   result <- file.copy(downloadResults$destFile, desiredPath)
        # }

        if (exists("stashToReplace", inherits = FALSE) && length(stashToReplace)) {
          hardLinkOrCopy(makeAbsolute(basename2(stashToReplace), destinationPath), stashToReplace,
                         verbose = verbose - 3)
        }

        tmpFile <- makeRelative(downloadResults$destFile, dirname(downloadResults$destFile))
        downloadResults$destFile <- makeAbsolute(tmpFile, destinationPath)
        # downloadResults$destFile <- file.path(destinationPath, basename(downloadResults$destFile))
      }
      # }
    } else {
      messagePreProcess(messSkipDownload, verbose = verbose)
      downloadResults <- list(needChecksums = 0, destFile = NULL)
    }
  } else {
    messagePreProcess("No downloading; no url", verbose = verbose)
  }
  # clean up from "directory" downloads
  if (exists("filenamesAlreadyHave", inherits = FALSE)) {
    downloadResults$destFile <- c(downloadResults$destFile, filenamesAlreadyHave)
  }
  downloadResults
}

missingFiles <- function(files, checkSums, destinationPath) {
  filesBasename <- makeRelative(files, destinationPath)
  if (is.null(files)) {
    result <- unique(checkSums$result)
  } else {
    result <- checkSums[checkSums$expectedFile %in% filesBasename, ]$result
  }
  if (length(result) == 0) result <- NA

  (!(all(compareNA(result, "OK")) && all(filesBasename %in% checkSums$expectedFile)) ||
      is.null(files))
}

assessGoogle <- function(url, archive = NULL, targetFile = NULL,
                         destinationPath = getOption("reproducible.destinationPath", "."),
                         verbose = getOption("reproducible.verbose", 1),
                         team_drive = NULL) {
  if (!requireNamespace("googledrive", quietly = TRUE)) {
    stop(.message$RequireNamespaceFn("googledrive", "to use google drive files"))
  }
  if (.isRstudioServer()) {
    .requireNamespace("httr", stopOnFALSE = TRUE)
    opts <- options(httr_oob_default = TRUE)
    on.exit(options(opts), add = TRUE)
  }

  # Establish auth state without ever prompting: use a loaded token, else try each
  # configured identity (OAuth email, then service account) and keep the first
  # that can actually read THIS file, else deauthorize and read the PUBLIC file's
  # metadata anonymously. Without this, `drive_get()`/`drive_ls()` below would
  # launch the OAuth prompt ("Is it OK to cache OAuth credentials ...") even for an
  # "Anyone with the link" file -- and the metadata read happens before (so
  # defeats) the no-auth download path.
  .gdrivePrepareAuth(url, team_drive = team_drive, verbose = verbose)
  on.exit(.gdriveRestoreAuth(), add = TRUE)

  # Drive is asked on every call (so a changed remote file is seen); the answer is kept in the
  # cache so this still works with no internet. See .gdriveMetadata().
  fileAttr <- tryCatch(
    .gdriveMetadata(url, shared_drive = team_drive, ls = isTRUE(isDirectory(url, FALSE)),
                    verbose = verbose),
    error = function(e) .stopGoogleDriveAccess(url, e))

  fileSize <- sapply(fileAttr$drive_resource, function(x) x$size)
  if (!is.null(unlist(fileSize))) {
    messageAboutFilesize(fileSize, verbose)
    # fileSize <- as.numeric(fileSize)
    # len <- length(fileSize)
    # if (len > 1)
    #   fileSize <- sum(fileSize)
    # class(fileSize) <- "object_size"
    # Fils <- singularPlural(c("File", "Files"), v = len)
    # isAre <- isAre(v = len)
    # messagePreProcess(Fils, " on Google Drive ", isAre, " ", format(fileSize, units = "auto"),
    #                   verbose = verbose
    # )
  }
  archive <- .isArchive(fileAttr$name)
  if (is.null(archive)) {
    if (is.null(targetFile)) {
      # make the guess
      targetFile <- fileAttr$name
    }
    downloadFilename <- targetFile # override if the targetFile is not an archive
  } else {
    archive <- file.path(destinationPath, basename2(archive))
    downloadFilename <- archive
  }
  attr(downloadFilename, "drive_resource") <- fileAttr$drive_resource
  # } else {
  #   downloadFilename <- archive
  # }
  if (exists("fileSize", inherits = FALSE)) {
    attr(downloadFilename, "fileSize") <- fileSize
  }

  return(downloadFilename)
}

.isRstudioServer <- function() {
  isRstudioServer <- FALSE

  if (isTRUE("tools:rstudio" %in% search())) { ## running in Rstudio
    rsAPIFn <- get(".rs.api.versionInfo", as.environment("tools:rstudio"))
    versionInfo <- rsAPIFn()
    if (!is.null(versionInfo)) {
      isRstudioServer <- identical("server", versionInfo$mode)
    }
  }
  isRstudioServer
}

SSL_REVOKE_BEST_EFFORT <- function(envir = parent.frame(1)) {
  # Take from https://github.com/rstudio/rstudio/issues/10163#issuecomment-1193316767 #
  prevCurlVal <- Sys.getenv("R_LIBCURL_SSL_REVOKE_BEST_EFFORT")
  Sys.setenv(R_LIBCURL_SSL_REVOKE_BEST_EFFORT = TRUE)
  on.exit2({#withr::defer({
    if (nzchar(prevCurlVal))
      Sys.setenv(R_LIBCURL_SSL_REVOKE_BEST_EFFORT = prevCurlVal)
    else
      Sys.unsetenv("R_LIBCURL_SSL_REVOKE_BEST_EFFORT")
  }, envir = envir)
}

on.exit2 <- function(expr, envir = sys.frame(-2), add = TRUE, after = TRUE) {
  funExpr <- as.call(list(function() expr))
  do.call(base::on.exit, list(funExpr, add, after), envir = envir)
}

dlErrorHandling <- function(failed, downloadResults, warns, messOrig, numTries, url,
                            fileToDownload, destinationPath, targetFile, checksumFile, verbose) {
  # CRAN policy: "Packages which use Internet resources should fail gracefully
  # with an informative message if the resource is not available or has changed
  # (and not give a check warning nor error)." dlErrorHandling() is only reached
  # after a real download attempt has failed, so when that happens while running
  # a test *on CRAN*, abort the remainder of that test block via skip() rather
  # than stop(). This must come before the message-specific stop()s below (e.g.
  # the "install httr2" path, which fires on the first attempt) so that no
  # download failure escapes as an error. skip() unwinds the call stack before
  # any downstream code (checksums, postProcess, ...) can choke on the missing
  # file, and needs no pre-flight internet check.
  #
  # The gate reads Sys.getenv("TESTTHAT")/("NOT_CRAN") directly rather than
  # testthat::is_testing() so it also works under _R_CHECK_DEPENDS_ONLY_ (the
  # "nosuggests" check), where requireNamespace("testthat") can be FALSE even
  # though testthat is loaded to run the tests. Where NOT_CRAN == "true" (local
  # dev, covr and downstream CI) a genuine failure still surfaces as an error, so
  # regressions are not masked; outside tests both env vars are unset, so
  # production behaviour is unchanged.
  if (identical(Sys.getenv("TESTTHAT"), "true") &&
      !identical(Sys.getenv("NOT_CRAN"), "true")) {
    testthat::skip(paste0("Download of ", url, " failed or is unavailable; ",
                          "skipping remainder of test on CRAN (policy: fail gracefully)"))
  }

  if (isTRUE(grepl(paste("already exists", .txtDownloadFailedFn(".+"), sep = "|"), downloadResults))) {
    stop(downloadResults)
  }

  if (isTRUE(grepl("already exists", downloadResults))) {
    stop(downloadResults)
  }

  SSLwarns <- grepl(.txtUnableToAccessIndex, warns)
  SSLwarns2 <- grepl("SSL peer certificate or SSH remote key was not OK", messOrig)
  if (any(SSLwarns) || any(SSLwarns2)) {
    SSL_REVOKE_BEST_EFFORT()
  }

  if (failed >= numTries) {
    isGID <- all(grepl("^[A-Za-z0-9_-]{33}$", url), # Has 33 characters as letters, numbers or - or _
                 !grepl("\\.[^\\.]+$", url)) # doesn't have an extension
    if (isGID) {
      urlMessage <- googledriveIDtoHumanURL(url)
      # urlMessage <- paste0("https://drive.google.com/file/d/", url)
    } else {
      urlMessage <- url
    }
    messCause <- if (any(grepl(.txtBrowserChallenge, c(downloadResults, messOrig), fixed = TRUE))) {
      paste0(.txtBrowserChallenge, "\n")
    } else if (any(grepl(.txtHashMismatch, c(downloadResults, messOrig), fixed = TRUE))) {
      "The file did not match the hash the server gives for it, twice.\n"
    } else {
      "This may be a permissions issue. Please check the url and permissions are correct.\n"
    }
    messCommon <- paste0(
      "Download of ", url, " failed. ", messCause,
      "If the url is correct, it is possible that manually downloading it will work. ",
      "To try this, with your browser, go to\n",
      urlMessage, ",\n ... then download it manually, give it this name: '", fileToDownload,
      "', and place file here: ", destinationPath
    )
    if (isInteractive() && getOption("reproducible.interactiveOnDownloadFail", TRUE)) {
      mess <- paste0(
        messCommon,
        ".\n ------- \nIf you have completed a manual download, press 'y' to continue; otherwise press any other key to stop now. ",
        "\n(To prevent this behaviour in the future, set options('reproducible.interactiveOnDownloadFail' = FALSE)  )"
      )
      if (failed == numTries + 2) {
        stop(paste(messOrig, collapse = "\n"))
      } else {
        messagePreProcess(mess, verbose = verbose + 1)
      }
      resultOfPrompt <- .readline("Type y if you have attempted a manual download and put it in the correct place: ")
      resultOfPrompt <- tolower(resultOfPrompt)
      if (!identical(resultOfPrompt, "y")) {
        stop(downloadResults, "\n", messOrig, "\nDownload failed")
      }
      downloadResults <- list(
        destFile = file.path(destinationPath, targetFile),
        needChecksums = 2
      )
    } else {
      message(downloadResults)
      stop(
        downloadResults, "\n", messOrig, "\n", messCommon, ".\n-------------------\n",
        "If manual download was successful, you will likely also need to run Checksums",
        " manually after you download the file with this command: ",
        "reproducible:::appendChecksumsTable(checkSumFilePath = '", checksumFile, "', filesToChecksum = '", targetFile,
        "', destinationPath = '", dirname(checksumFile), "', append = TRUE)"
      )
    }
  } else {
    if (failed > 1) Sys.sleep(0.5) else SSL_REVOKE_BEST_EFFORT() # uses withr::defer to remove it after this test
  }

  # # ELIOT removed this as httr is being deprecated --> the above chunk should work
  # # if (any(grepl("SSL peer certificate or SSH remote key was not OK", messOrig))) {
  # #   # THIS IS A MAJOR WORK AROUND FOR SSL ISSUES IN SOME WORK ENVIRONMENTS. NOT ADVERTISED.
  # #   # https://stackoverflow.com/questions/46331066/quantmod-ssl-unable-to-get-local-issuer-certificate-in-r
  # #   if (isFALSE(as.logical(Sys.getenv("REPRODUCIBLE_SSL_VERIFYPEER")))) {
  # #     .requireNamespace("httr", stopOnFALSE = TRUE)
  # #     message(
  # #       "Temporarily setting ssl_verifypeer to FALSE because ",
  # #       "'SSL peer certificate or SSH remote key was not OK'"
  # #     )
  # #     sslOrig <- httr::set_config(httr::config(ssl_verifypeer = FALSE))
  # #     on.exit(httr::set_config(sslOrig), add = TRUE)
  # #   }
  # # }
  #
  # # if (any(grepl("is required but not yet installed", messOrig))) {
  # #   failed <- numTries + 2
  # # }
  # if (failed >= numTries) {
  #   isGID <- all(grepl("^[A-Za-z0-9_-]{33}$", url), # Has 33 characters as letters, numbers or - or _
  #                !grepl("\\.[^\\.]+$", url)) # doesn't have an extension
  #   if (isGID) {
  #     urlMessage <- paste0("https://drive.google.com/file/d/", url)
  #   } else {
  #     urlMessage <- url
  #   }
  #   messCommon <- paste0(
  #     "Download of ", url, " failed. This may be a permissions issue. ",
  #     "Please check the url and permissions are correct.\n",
  #     "If the url is correct, it is possible that manually downloading it will work. ",
  #     "To try this, with your browser, go to\n",
  #     urlMessage, ",\n ... then download it manually, give it this name: '", fileToDownload,
  #     "', and place file here: ", destinationPath
  #   )
  #   if (isInteractive() && getOption("reproducible.interactiveOnDownloadFail", TRUE)) {
  #     mess <- paste0(
  #       messCommon,
  #       ".\n ------- \nIf you have completed a manual download, press 'y' to continue; otherwise press any other key to stop now. ",
  #       "\n(To prevent this behaviour in the future, set options('reproducible.interactiveOnDownloadFail' = FALSE)  )"
  #     )
  #     if (failed == numTries + 2) {
  #       stop(paste(messOrig, collapse = "\n"))
  #     } else {
  #       messagePreProcess(mess, verbose = verbose + 1)
  #     }
  #     resultOfPrompt <- .readline("Type y if you have attempted a manual download and put it in the correct place: ")
  #     resultOfPrompt <- tolower(resultOfPrompt)
  #     if (!identical(resultOfPrompt, "y")) {
  #       stop(downloadResults, "\n", messOrig, "\nDownload failed")
  #     }
  #     downloadResults <- list(
  #       destFile = file.path(destinationPath, targetFile),
  #       needChecksums = 2
  #     )
  #   } else {
  #     message(downloadResults)
  #     stop(
  #       downloadResults, "\n", messOrig, "\n", messCommon, ".\n-------------------\n",
  #       "If manual download was successful, you will likely also need to run Checksums",
  #       " manually after you download the file with this command: ",
  #       "reproducible:::appendChecksumsTable(checkSumFilePath = '", checksumFile, "', filesToChecksum = '", targetFile,
  #       "', destinationPath = '", dirname(checksumFile), "', append = TRUE)"
  #     )
  #   }
  # } else {
  #   Sys.sleep(0.5)
  # }
  downloadResults
}

.downloadErrorFn <- function(xxxx) {
  try(stop(xxxx))
}

runDlFun <- function(args, dlFun) {
  argsOrig <- args
  formsDlFun <- formalArgs(dlFun)
  argsKeep <- intersect(formsDlFun, names(args))
  args <- args[argsKeep]
  for (iii in 1:2) {
    out <- try(do.call(dlFun, args = args), silent = TRUE)
    if (!is(out, "try-error")) {
      break
    }
    args <- argsOrig
  }
  out
}

#' Purge the checksums of a single file
#'
#' This is a manual way of achieving `prepInputs(..., purge = 7)`, useful in cases
#' where `prepInputs` is not called directly by the user, so it would be difficult
#' to set `purge = 7`.
#' @inheritParams downloadFile
#' @param fileToRemove The filename to remove from the `checksumFile`
#'
#' @export
#' @return NULL. Run for its side effect, namely, and file removed from the \file{CHECKSUMS.txt}
#'   file.
#' @examples
#' # Set up a small CHECKSUMS.txt-like file, then purge one entry
#' tf <- tempfile(fileext = ".txt")
#' data.table::fwrite(
#'   data.table::data.table(file = c("a.tif", "b.tif"), checksum = c("x1", "x2")),
#'   tf
#' )
#' purgeChecksums(tf, "a.tif")
#' data.table::fread(tf)
#' unlink(tf)
#'
purgeChecksums <- function(checksumFile, fileToRemove) {
  dt <- data.table::fread(checksumFile, colClasses = "character")
  dtNew <- dt[!file %in% fileToRemove]
  ## Written as Checksums() writes it. fwrite()'s commas made a CHECKSUMS.txt that Checksums()
  ## (read.table(), whitespace-separated) read as one column named "file.checksum.filesize...".
  writeChecksumsTable(as.data.frame(dtNew), checksumFile, dots = list())
}

download_resumable_httr2 <- function(file_name, local_path, gdriveDetails, fileSize = NULL,
                                     verbose = getOption("reproducible.verbose")) {
  .requireNamespace("googledrive", stopOnFALSE = TRUE)

  ## Normalize path to avoid issues with ~
  local_path_expanded <- normalizePath(local_path, mustWork = FALSE)

  if (missing(gdriveDetails)) {
    isGD <- isGoogleDriveURL(file_name) || inherits(file_name, "drive_id")

    completed <- FALSE
    if (isGD) {
      gdriveDetails <- .gdriveRetry(googledrive::drive_get(file_name))
    }
  } else {
    isGD <- TRUE
  }

  if (isGD) {
    file_id <- gdriveDetails$id
    fileSize <- as.numeric(gdriveDetails$drive_resource[[1]]$size)
    file_name <- googledriveIDtoDownloadURL(file_id)
    bearer <- .get_fresh_gd_bearer()  # refresh token via gargle before use
  } else {
    if (is.null(fileSize)) {
      fileSize <- getRemoteFileSize(isGD, url)
    }
  }

  if ( (isGD &&  isWindows()) || nzchar(Sys.which("curl")) %in% FALSE ||
      fileSize < 1e9) { # i.e., < 1GB can just use the simpler httr2 progress
    ## Google Drive download using httr2 (no resume support)
    ## Retry once on 401: the token may have expired mid-session; refresh and retry.
    con <- file(local_path_expanded, open = "wb")
    on.exit(try(close(con), silent = TRUE), add = TRUE)

    for (.attempt in 1:2) {
      req <- httr2::request(file_name)
      if (isGD) req <- req |> httr2::req_auth_bearer_token(bearer)
      req <- tryCatch(req |> httr2::req_progress(), error = function(e) req)

      err <- tryCatch({
        resp <- httr2::req_perform(req)
        body <- httr2::resp_body_raw(resp)
        writeBin(body, con)
        completed <- TRUE
        NULL
      }, error = function(e) e)

      if (is.null(err)) break  # success

      is401 <- inherits(err, "httr2_http_401") ||
        grepl("401", conditionMessage(err), fixed = TRUE)
      if (.attempt < 2L && is401 && isGD) {
        messagePreProcess("Google Drive token expired (HTTP 401); refreshing and retrying...",
                          verbose = verbose)
        bearer <- .get_fresh_gd_bearer(force_refresh = TRUE)
      } else {
        stop("Google Drive download failed: ", conditionMessage(err))
      }
    }

  } else {
    if (!isWindows() && nzchar(Sys.which("curl"))) {
      # Use download.file with curl on Linux/macOS
      method <- "curl"
      if (!isGD) {
        extra_args <- "-C -"
        messagePreProcess("Using 'curl' with resume support on Linux/macOS.", verbose = verbose)
      }

      for (.attempt in 1:2) {
        if (isGD)
          extra_args <- paste("-L -H", shQuote(paste("Authorization: Bearer", bearer)))
        err <- tryCatch({
          utils::download.file(
            url = file_name,
            destfile = local_path_expanded,
            method = method,
            quiet = verbose < 1,
            extra = extra_args
          )
          completed <- TRUE
          NULL
        }, error = function(e) e)

        if (is.null(err)) break

        is401 <- grepl("401", conditionMessage(err), fixed = TRUE)
        if (.attempt < 2L && is401 && isGD) {
          messagePreProcess("Google Drive token expired (HTTP 401); refreshing and retrying...",
                            verbose = verbose)
          bearer <- .get_fresh_gd_bearer(force_refresh = TRUE)
        } else {
          stop("Non-Google Drive download failed: ", conditionMessage(err))
        }
      }

    } # else {
      # # Use httr2 for non-Google Drive downloads on Windows or if curl is unavailable
      # downloaded_bytes <- if (file.exists(local_path_expanded)) file.info(local_path_expanded)$size else 0
      #
      # # Try to get total size
      # head_resp <- try(httr::HEAD(file_name), silent = TRUE)
      # total_size <- if (inherits(head_resp, "response")) {
      #   as.numeric(httr::headers(head_resp)[["content-length"]])
      # } else {
      #   NA
      # }
      #
      # req <- httr2::request(file_name)
      #
      # if (!is.na(total_size) && total_size > downloaded_bytes) {
      #   req <- req |>
      #     httr2::req_headers(Range = paste0("bytes=", downloaded_bytes, "-"))
      # }
      #
      # req <- req |> httr2::req_progress()
      #
      # con <- file(local_path_expanded, open = if (downloaded_bytes > 0) "ab" else "wb")
      # on.exit(try(close(con), silent = TRUE), add = TRUE)
      #
      # tryCatch({
      #   resp <- httr2::req_perform(req)
      #   body <- httr2::resp_body_raw(resp)
      #   writeBin(body, con)
      #   completed <- TRUE
      #   # message("Non-Google Drive download completed using httr2.")
      # }, error = function(e) {
      #   stop("Download failed: ", e$message)
      # })
    # }
  }

  if (isTRUE(completed)) {
    messagePreProcess("Download of " , local_path, " complete",  verbose = verbose)
  }
}

messageAboutFilesize <- function(fileSize, verbose, msgMiddle = " on Google Drive ") {
  fileSize <- as.numeric(fileSize)
  len <- length(fileSize)
  if (len > 1)
    fileSize <- sum(fileSize)
  class(fileSize) <- "object_size"
  Fils <- singularPlural(c("File", "Files"), v = len)
  isAre <- isAre(v = len)
  messagePreProcess(Fils, msgMiddle, isAre, " ", format(fileSize, units = "auto"),
                    verbose = verbose
  )
}

googledriveIDtoDownloadURL <- function(id) {
  paste0("https://www.googleapis.com/drive/v3/files/", id, "?alt=media")
}

## Fetch a Google Drive bearer token.  When force_refresh = TRUE, trigger
## gargle's auto-refresh by making a lightweight drive_user() API call through
## httr — this is the safe way to refresh without calling Token2.0$refresh()
## directly (which writes to the gargle cache and can fail on read-only mounts).
.get_fresh_gd_bearer <- function(force_refresh = FALSE) {
  if (!googledrive::drive_has_token())
    stop("no googledrive token discovered; run drive_auth() to authenticate.")
  if (force_refresh)
    tryCatch(googledrive::drive_user(), error = function(e) NULL)
  googledrive::drive_token()$auth_token$credentials$access_token
}

googledriveIDtoHumanURL <- function(id) {
  paste0("https://drive.google.com/file/d/", id)
}


getRemoteFileSize <- function(isGD, url) {
  if (isGD) {
    file <- .gdriveRetry(googledrive::drive_get(url))
    file_id <- file$id
    download_url <- googledriveIDtoDownloadURL(file_id)
    total_size <- as.numeric(file$drive_resource[[1]]$size)
  } else {
    download_url <- url
    head_resp <- httr::HEAD(download_url)
    total_size <- as.numeric(httr::headers(head_resp)[["content-length"]])
  }
  total_size
}
