## This is an incomplete file; it will be slowly transitioned to have all messaging here
## Any new message should be written as a .messageGreps entry, then used in the functions
## with the mess*.
## All messages and message-generating functions are stored in the .message environment,
## to allow updating (i.e., `.message$PreProcessIndent`).

#' @keywords internal
#' @rdname pkgEnv
.message <- new.env()

.message$sameNameOtherUrl <- function(file, oldUrl, url)
  paste0("Two urls share the file name ", basename(file), " in this destinationPath (",
         paste(unique(oldUrl), collapse = ", "), " and ", url, "); the file from the first was replaced ",
         "by the second's. Use a separate destinationPath for each url to keep both.")

.message$SkipDownload <- "Skipping download of url; local copy already exists and passes checksums"

## prepInputsCOG(): the windowed read of a remote GeoTiff can't be done
.message$cogFallbackTxt <- "downloading the whole file instead of reading only the area of `to`"
.message$cogFallback <- function(why)
  paste0("prepInputsCOG: ", why, "; ", .message$cogFallbackTxt)
.message$cogNoOverlapTxt <- "does not overlap the remote raster"
.message$cogNoOverlap <- function(url)
  paste0("The area of `to` (or cropTo/maskTo) ", .message$cogNoOverlapTxt, ":\n", url)

.message$stopNeedArchive <- function(archive)
  paste0("Please install.packages('archive') to extract files from \n", archive)

## Each retry over `dontUses` drops an extraction tool, so the last attempt's error says only
## that no tool was left (stopNeedArchive), whatever went wrong. Report every attempt's error,
## the first (all tools available) first.
.message$stopAllExtractAttempts <- function(archive, errs) {
  tools <- vapply(dontUses[seq_along(errs)], function(d) {
    if (is.null(d)) "with all tools" else paste("without", paste(d, collapse = " or "))
  }, character(1))
  keep <- !duplicated(errs)
  paste0("Every attempt to read ", archive, " failed:\n",
         paste0("  ", tools[keep], ": ", trimws(errs[keep]), collapse = "\n"))
}

## Advice for installing an archive-extraction binary. Defined once: both the
## "7z has no RAR codec" and the "no 7z/unrar at all" paths offer it, and the
## two must not drift apart.
.message$installArchiveBinary <- paste0(
  "--------------------------\n",
  "apt install p7zip p7zip-rar p7zip-full -y   ## Debian/Ubuntu\n",
  "yum install p7zip p7zip-plugins -y          ## RHEL/Fedora\n",
  "brew install p7zip                          ## macOS\n",
  "--------------------------\n"
)

.message$sevenZipNoRarTxt <- "reports no RAR support, so .rar archives may not extract"

.message$sevenZipNoRar <- function()
  paste0("This '7z' ", .message$sevenZipNoRarTxt, ".\n",
         "Install the p7zip RAR codec, or 'unrar':\n",
         .message$installArchiveBinary)

.message$missingUnrarTxt <-
  "Neither '7z' nor 'unrar' was found; one is needed for .rar and .7z archives, and '7z' for any archive over 2 GB"

## `withInstall = FALSE` for the call site that only states the problem.
.message$missingUnrar <- function(withInstall = TRUE) {
  m <- paste0(.message$missingUnrarTxt, ";\n")
  if (isTRUE(withInstall)) {
    m <- paste0(m, "Try installing with, e.g.,: \n", .message$installArchiveBinary)
  }
  m
}

.message$forkChildFailedTxt <- "some parallel workers failed; retrying those serially"

.message$forkChildFailed <- function(n, what)
  paste0(.message$forkChildFailedTxt, " (", n, " ", what,
         "). mclapply() marks every value a dead worker was given as failed, so ",
         "ignoring this would silently drop them.")

.message$forkChildFailedHard <- function(n, what)
  paste0(n, " ", what, " could not be completed, even serially")

.message$memfracTooLowTxt <- "terraOptions(memfrac) below 0.1 makes terra very slow"

.message$memfracTooLow <- function(memfrac)
  paste0(.message$memfracTooLowTxt, "; using memfrac = 0.1 for this call (it was ", memfrac,
         "). To keep rasters out of memory, set terraOptions(memfrac = 0.1, todisk = TRUE).")

.message$gadmFallbackTxt <- "could not retrieve GADM boundaries"

.message$gadmFallback <- function(tileGrid, path, err = NULL)
  paste0(
    .message$gadmFallbackTxt, " for ", encodeString(tileGrid, quote = "'"),
    if (!is.null(err) && nzchar(err)) paste0(": ", err) else "",
    ".\n  Using a fixed Canada-wide extent for the tile grid instead, so the ",
    "tiles may not match your area of interest.",
    "\n  Downloads were attempted into: ", path,
    "\n  To keep them across sessions, set `geodata::geodata_path()` or ",
    "`options(reproducible.destinationPathShared = )`."
  )

## `fun` may be a function, a quoted call, a symbol, or the name of a function as
## a string (optionally "pkg::name"). Each form resolves through a different
## lookup, and each lookup failing on its own reports only what it happened to
## hit -- "object 'hello' not found", "there is no package called 'nopkg'", or,
## for an unresolvable symbol, "use of NULL environment is defunct". None name
## the argument at fault, which is unhelpful for the mistake that actually
## produces them: passing a *filename* as `fun`.
.message$stopFunNotResolvedTxt <-
  "`fun` should be a valid function, the name of that function, or a quoted call"

.message$stopFunNotResolved <- function(fun)
  paste0(.message$stopFunNotResolvedTxt, "; could not resolve '",
         paste(format(fun), collapse = " "), "'")

.message$Greps <- list(
  studyArea_Spatial = "The \\'studyArea\\' provided is not a Spatial\\* object.",
  rasterToMatch_Raster = "The \\'rasterToMatch\\' provided is not a Raster\\* object.",
  anySpatialClass = "Raster\\*, Spat\\*, sf or Spatial object"
)

.message$PreProcessIndentOrig <- .message$PreProcessIndent <- ""

.message$CacheIndent <- "    "

.message$Spatial <- lapply(.message$Greps, gsub, pattern = "\\\\", replacement = "")

.message$cacheGeoDomainContained <- "Spatial domain is contained within the url; returning the object"
.message$cacheGeoDomainNotContained <- "Domain is not contained within the targetFile; running FUN"
.message$cacheGeoNoRemoteExists <- "No remote targetFile exists; starting to build a new one"

.message$LoadedCacheResult <- function(src = 1) {
  srcPoss <- c("Cached", "Memoised")
  if (is.numeric(src)) {
    src <- srcPoss[src]
  } else if (is.character(src)) {
    src <- srcPoss[grepl(src, srcPoss)]
  }
  paste0("Loaded! ", src, " result from previous")
}

.message$overwriting <- function(names, type = c("function", "userTags"), verbose) {
  messageCache("Overwriting Cache entry with ", type[1],": '", paste(names, collapse = ", "), "'",
               verbose = verbose
  )
}

.message$changingFormatTxt <- "Changing format of Cache entry from"

.message$changingFormat <- function(prevFile, newFile) {
  paste0("     (", .message$changingFormatTxt, " ", fileExt(prevFile), " to ",
  fileExt(newFile), ")")
}


.message$AddingToMemoised <- "(and added a memoised copy)"

.message$LoadedCache <- function(root, functionName) {
  paste0(root, " ", functionName, " call")
}

.message$BecauseOfA <- "...because of (a)"

.message$BecauseOfA <- "  "

.message$NoCachePathSupplied <- "No cachePath supplied"

.message$NoCacheRepoSuppliedGrep <- paste0(.message$NoCachePathSupplied, " and.+getOption\\('reproducible.cachePath'\\).+is.+inside")

.message$RequireNamespaceFn <- function(pkg, messageExtra = character(), minVersion = NULL) {
  mess <- paste0(
    pkg, if (!is.null(minVersion)) {
      paste0("(>=", minVersion, ")")
    }, " is required but not yet installed. Try: ",
    "install.packages('", pkg, "')"
  )
  if (length(messageExtra) > 0) {
    mess <- paste(mess, messageExtra)
  }
  mess
}

#' Use `message` with a consistent use of `verbose`
#'
#' This family has a consistent use of `verbose` allowing messages to be
#' turned on or off or verbosity increased or decreased throughout the family of
#' messaging in `reproducible`.
#'
#' - `messageDF` uses `message` to print a clean square data structure.
#' - `messageColoured` allows specific colours to be used.
#' - `messageQuestion` sets a high level for `verbose` so that the message always gets asked.
#'
#' @param df A data.frame, data.table, matrix
#' @param round An optional numeric to pass to `round`
#' @param colour Passed to `getFromNamespace(colour, ns = "cli")`,
#'   so any colour that `cli` can use
#' @param colnames Logical or `NULL`. If `TRUE`, then it will print
#'   column names even if there aren't any in the `df` (i.e., they will)
#'   be `V1` etc., `NULL` will print them if they exist, and `FALSE`
#'   which will omit them.
#' @param verboseLevel The numeric value for this `message*` call, equal or above
#'   which `verbose` must be. The higher this is set, the more unlikely the call
#'   will show a message.
#' @param indent An integer, indicating whether to indent each line
#' @inheritParams base::message
#'
#' @return
#' Used for side effects. This will produce a message of a structured `data.frame`.
#'
#' @inheritParams Cache
#'
#' @export
#' @importFrom data.table is.data.table as.data.table
#' @importFrom utils capture.output
#' @rdname messageColoured
messageDF <- function(df, round, colour = NULL, colnames = NULL, indent = NULL,
                      verbose = getOption("reproducible.verbose"), verboseLevel = 1,
                      appendLF = TRUE) {
  if (isTRUE(verboseLevel <= verbose)) {
    origColNames <- if (is.null(colnames) || isTRUE(colnames)) colnames(df) else NULL

    if (is.matrix(df)) {
      df <- as.data.frame(df)
    }
    if (!is.data.table(df)) {
      df <- as.data.table(df)
    }
    df <- Copy(df)
    skipColNames <- if (is.null(origColNames) && !isTRUE(colnames)) TRUE else FALSE
    if (!missing(round)) {
      isNum <- sapply(df, is.numeric)
      isNum <- colnames(df)[isNum]
      for (Col in isNum) {
        set(df, NULL, Col, round(df[[Col]], round))
      }
    }
    outMess <- capture.output(df)
    outMess <- paddDFInitial(outMess, rows = 1:2, .spaceTmpChar, colour)

    if (skipColNames) outMess <- outMess[-1]
    outMess <- .addSlashNToAllButFinalElement(outMess)
    messageColoured(outMess, indent = indent, hangingIndent = FALSE,
                    colour = colour, verbose = verbose,
                    verboseLevel = verboseLevel, appendLF = appendLF)
    # out <- lapply(outMess, function(x) {
    #   messageColoured(x,
    #     colour = colour, indent = indent, appendLF = appendLF, verbose = verbose,
    #     verboseLevel = verboseLevel
    #   )
    # })
  }
}

#' @export
#' @rdname messageColoured
messagePrepInputs <- function(..., appendLF = TRUE,
                              verbose = getOption("reproducible.verbose"),
                              verboseLevel = 1) {
  messageColoured(...,
                  colour = getOption("reproducible.messageColourPrepInputs"),
                  verboseLevel = verboseLevel, verbose = verbose, appendLF = appendLF
  )
}

#' @export
#' @rdname messageColoured
messagePreProcess <- function(..., appendLF = TRUE,
                              verbose = getOption("reproducible.verbose"),
                              verboseLevel = 1) {
  messageColoured(..., indent = .message$PreProcessIndent,
                  colour = getOption("reproducible.messageColourPrepInputs"),
                  verboseLevel = verboseLevel, verbose = verbose, appendLF = appendLF
  )
}

#' @export
#' @rdname messageColoured
messageCache <- function(..., colour = getOption("reproducible.messageColourCache"),
                         verbose = getOption("reproducible.verbose"), verboseLevel = 1,
                         appendLF = TRUE) {
  if (isTRUE(verboseLevel <= verbose)) { # this is duplicate of messageColoured; but will be faster
    needIndent <- any(grepl("\b", unlist(list(...))))
    indent <- if (isTRUE(!needIndent)) .message$PreProcessIndent else ""
    messageColoured(..., indent = indent, # .message$CacheIndent,
                    colour = colour, appendLF = appendLF,
                    verboseLevel = verboseLevel, verbose = verbose
    )
  }
}

#' @export
#' @rdname messageColoured
messageQuestion <- function(..., verboseLevel = 0, appendLF = TRUE) {
  # force this message to print
  messageColoured(...,
                  colour = getOption("reproducible.messageColourQuestion"),
                  verbose = 10, verboseLevel = verboseLevel, appendLF = appendLF
  )
}

#' @rdname messageColoured
.messageFunctionFn <- function(..., appendLF = TRUE, verbose = getOption("reproducible.verbose"),
                               verboseLevel = 1) {
  fn <- cliCol(getOption("reproducible.messageColourFunction"))
  fn(paste0(..., collapse = " ")) # a vector (e.g., a multi-line format()) would repeat the whole message
}

#' @param colour Any colour that can be understood by `cli`
#' @param hangingIndent Logical. If there are `\n`, should there be a handing indent of 2 spaces.
#'   Default is `TRUE`
#' @param ... Any character vector, passed to `paste0(...)`
#'
#' @export
#' @importFrom utils getFromNamespace
#' @rdname messageColoured
messageColoured <- function(..., colour = NULL, indent = NULL, hangingIndent = TRUE,
                            verbose = getOption("reproducible.verbose", 1),
                            verboseLevel = 1, appendLF = TRUE) {

  if (isTRUE(verboseLevel <= verbose)) {

    # if (getOption("reproducible.useCli", TRUE)) {
      mess <- paste0(..., collapse = "")
      # if (grepl("cacheIdInCache", mess)) browser()
      indentNum <- indent
      if (!is.null(indent))
        if (is.character(indent))
          indentNum <- cli::ansi_nchar(indent)
      if (is.null(indent)) indentNum <- 0

      # browser()
      # mess <- ansi_trimws_pureR(mess, "both")
      mess <- cli::ansi_trimws(mess, which = c("both"))
      # if (!all(mess2 == mess)) browser()
      if (any(grepl(.spaceTmpChar, mess)))
        mess <- gsub(.spaceTmpChar, " ", mess)
      hasSlashN <- any(grepl("\n", mess)) # faster than gregexpr that needs to count in the string
      if (!hasSlashN && cli::ansi_nchar(mess) > cli::console_width())
        mess <- cli::ansi_strwrap(x = mess,
                                  indent = indentNum,
                                  exdent = indentNum + hangingIndent * 2,
                                  simplify = TRUE)
      mess <- .addSlashNToAllButFinalElement(mess)

      if (!is.null(colour)) {
        fn <- cliCol(colour)
        hasSlashN2 <- gregexpr("\n", mess)[[1]]
        if (sum(hasSlashN2 > 0)) {
          mess <- paste0(fn(unlist(strsplit(mess, split = "\n"))), collapse = "\n")
        } else {
          # fn <- get(paste0("col_", colour), envir = asNamespace('cli'))
          mess <- fn(mess) # add the colour
        }
      }

      message(mess)

    # } else {
    #
    #   needCli <- FALSE
    #   if (!is.null(colour)) {
    #     if (is.character(colour)) {
    #       needCli <- TRUE
    #     }
    #   }
    #   mess <- paste0(..., collapse = "")
    #   if (!is.null(indent)) {
    #     mess <- paste0(indent, mess)
    #   }
    #
    #   # do line wrap with hanging indent
    #   maxLineLngth <- getOption("width") - 10 # 10 is a "buffer" for Rstudio miscalculations
    #   chars <- nchar(mess)
    #   if (chars > maxLineLngth) {
    #     splitOnSlashN <- strsplit(mess, "\n")
    #     newMess <- lapply(splitOnSlashN, function(m) {
    #       anyOneLine <- any(nchar(m) > maxLineLngth)
    #       if (anyOneLine) {
    #         messSplit <- strsplit(mess, split = " ")
    #         remainingChars <- chars
    #         messBuild <- character()
    #         while (remainingChars > maxLineLngth) {
    #           whNewLine <- which(cumsum(nchar(messSplit[[1]]) + 1) >= maxLineLngth)[1] - 1
    #           if (anyNA(whNewLine)) browser()
    #
    #           keepInd <- 1:whNewLine
    #           newMess <- paste(messSplit[[1]][keepInd], collapse = " ")
    #           messBuild <- c(messBuild, newMess)
    #           if (is.null(indent)) {
    #             # if it starts with a space -- that is the indent that is needed
    #             if (startsWith(newMess, " ")) {
    #               indent <<- sub("^( +).+", "\\1", newMess)
    #               if (grepl("^ +\\.\\.\\.", newMess)) {
    #                 indent <<- paste0(indent, " ")
    #               }
    #             } else {
    #               indent <<- ""
    #             }
    #
    #           }
    #           messSplit[[1]] <- messSplit[[1]][-keepInd]
    #           remainingChars <- remainingChars - nchar(newMess) - 1
    #           hangingIndent <<- TRUE
    #         }
    #         newMess <- paste(messSplit[[1]], collapse = " ")
    #         m <- c(messBuild, newMess)
    #       }
    #       m
    #     })
    #     mess <- unlist(newMess)
    #     mess <- paste0(.addSlashNToAllButFinalElement(mess), collapse = "")
    #   }
    #   hi <- if (isTRUE(hangingIndent)) paste0(indent, .message$BecauseOfA) else indent
    #   if (any(grepl("\n", mess))) {
    #     mess <- gsub("\n *", paste0("\n", hi), mess)
    #   }
    #   if (any(grepl(.spaceTmpChar, mess)))
    #     mess <- gsub(.spaceTmpChar, " ", mess)
    #   if (needCli && requireNamespace("cli", quietly = TRUE)) {
    #     mess <- lapply(strsplit(mess, "\n"), function(m)
    #       paste0(cliCol(colour)(m)))[[1]]
    #     mess <- .addSlashNToAllButFinalElement(mess)
    #     message(mess, appendLF = appendLF)
    #   } else {
    #     if (needCli && !isTRUE(.pkgEnv$.checkedCli) && !.requireNamespace("cli")) {
    #       message("To add colours to messages, install.packages('cli')", appendLF = appendLF)
    #       .pkgEnv$.checkedCli <- TRUE
    #     }
    #     message(mess, appendLF = appendLF)
    #   }
    # }
  }

}

#' @keywords internal
.message$CacheSize <- function(x, artifacts = NULL, cacheTable,
                              verbose = getOption("reproducible.verbose")) {
  tagCol <- "tagValue"
  if (missing(cacheTable)) {
    a <- showCache(x, verbose = verbose - 1, sorted = FALSE)
  } else {
    a <- cacheTable
  }
  cn <- if (any(colnames(a) %in% "tag")) "tag" else "tagKey"

  nas <- a[[.cacheTableTagColName()]] %in% "NA" & a[[cn]] == "object.size"
  if (any(nas))
    a <- a[!nas]

  b <- a[a[[cn]] == "object.size", ]
  if (any(colnames(a) %in% "tag")) {
    fsTotal <- sum(as.numeric(unlist(lapply(strsplit(b[[cn]], split = ":"), function(x) x[[2]])))) / 4
  } else {
    fsTotal <- sum(as.numeric(b[[.cacheTableTagColName()]])) / 4
  }
  fsTotalRasters <- sum(file.size(dir(file.path(x, "rasters"), full.names = TRUE, recursive = TRUE)))
  fsTotal <- fsTotal + fsTotalRasters
  class(fsTotal) <- "object_size"
  preMessage1 <- "  Total (including Rasters): "

  b <- a[a[[.cacheTableHashColName()]] %in% artifacts &
           (a[[cn]] %in% "object.size"), ]
  if (cn == "tag") {
    fs <- sum(as.numeric(unlist(lapply(strsplit(b[[cn]], split = ":"), function(x) x[[2]])))) / 4
  } else {
    fs <- sum(as.numeric(b[[.cacheTableTagColName()]])) / 4
  }

  class(fs) <- "object_size"
  preMessage <- "  Selected objects (not including Rasters): "

  messageCache("Cache size: ", verbose = verbose)
  messageCache(preMessage1, format(fsTotal, "auto"), verbose = verbose)
  messageCache(preMessage, format(fs, "auto"), verbose = verbose)
}

.message$ObjToRetrieveFn <- function(funName) {
  paste0("Object to retrieve (fn: ", .messageFunctionFn(funName))
}

.message$IndentDefault <- 1

.message$FileLinkUsed <- function(ftL, fts, verbose) {
  # one line per entry, not per file: an entry with many files (e.g., a list of rasters) linked all of them
  more <- if (length(fts) > 1) paste0(" (and ", length(fts) - 1, " more)") else ""
  messageCache("  (A file with identical properties already exists in the Cache: ", basename(ftL[1]), more,
               "; the newly added ", basename(fts[1]), more,
               if (nzchar(more)) " are file.links to those files)" else " is a file.link to that file)",
               verbose = verbose
  )
}


.cacheMessageObjectSize <- function(otsObjSize, isBig) {
  if (!anyNA(otsObjSize)) {
    class(otsObjSize) <- "object_size"
    osMess <- format(otsObjSize, units = "auto")[isBig]
  } else {
    osMess <- ""
  }
  osMess
}


.message$SavedTxt <- "Saved! Cache file: "

.message$Saved <- function(cachePath, outputHash, functionName,
                           cacheSaveFormat = getOption("reproducible.cacheSaveFormat"), verbose) {
  postMess <- ""
  if (isTRUE(getOption("reproducible.useMemoise")))
    postMess <- paste0(" ", .message$AddingToMemoised)
  messageCache(.message$SavedTxt,
               basename2(CacheStoredFile(cachePath = cachePath, cacheId = outputHash,
                                         cacheSaveFormat = cacheSaveFormat)),
               "; fn: ", .messageFunctionFn(functionName), postMess,
               verbose = verbose)
}


.message$useCacheIsFALSE <- function(nestLevel, functionName, useCache, verbose) {
  ## With e.g. SpaDES.core's spades.useCache = "eventsOnly", every Cache() call is skipped
  ## and this would print hundreds of times per run. Show it on the 1st skipped call and
  ## every 50th after (one session-wide count, in .pkgEnv); verbose >= 2 shows every one.
  n <- .pkgEnv$useCacheFALSECount <- .pkgEnv$useCacheFALSECount + 1L
  every <- 50L
  showAll <- isTRUE(verbose >= 2)
  if (!showAll && (n - 1L) %% every != 0L) return(invisible())
  nestedLev <- max(0, as.numeric(nestLevel)) ## nestedLev >= 0
  spacing <- paste(collapse = "", rep("  ", nestedLev))
  messageCache(spacing, "useCache is ", useCache,
               "; skipping Cache on function ", functionName,
               if (nestedLev > -1) paste0(" (currently running nested Cache level ", nestedLev + 1, ")"),
               if (!showAll) paste0(" (this message is shown once per ", every, " skipped calls)"),
               verbose = verbose
  )
}

.message$cacheIdSameTxt <- "cacheId is same as calculated hash"
.message$cacheIdNotSameTxt <- function(cacheId)
  paste0("cacheId is not same as calculated hash. Manually searching for cacheId:", cacheId)

.message$cacheIdNotAssessed <- function(cacheId)
  paste0("cacheId passed to override automatic digesting; using ", cacheId)

.message$SavingToCacheTxt <- function(isBig, userTags, functionName, cacheId, otsObjSize, osMess) {
  if (missing(otsObjSize))
    otsObjSize <- objectSizeGetFromUserTags(userTags)
  if (missing(isBig))
    isBig <- isTRUE(otsObjSize > .objectSizeMinForBig)
  if (missing(osMess))
    osMess <- .cacheMessageObjectSize(otsObjSize, isBig)

  c(
    "Saving ", "large "[isBig], "object (fn: ", .messageFunctionFn(functionName),
    ", cacheId: ", cacheId, ") to Cache", ": "[isBig],
    osMess
  )
}

.message$IndentUpdate <- function(nchar = .message$IndentDefault, envir = parent.frame(), ns = "reproducible") {
  val <- paste0(rep(" ", nchar), collapse = "")
  .message$PreProcessIndent <- paste0(.message$PreProcessIndent, val)
  on.exit2(# withr::defer(
    envir = envir,
    expr =
      {
        .message$PreProcessIndent <- gsub(paste0(val, "$"), "", .message$PreProcessIndent)
      }
  )
}

.message$IndentRevert <- function(nchar = .message$IndentDefault, envir = parent.frame(), ns = "reproducible") {
  val <- paste0(rep(" ", nchar), collapse = "")
  .message$PreProcessIndent <- gsub(paste0(val, "$"), "", .message$PreProcessIndent)
  # browser()

  # Base R equivalent of withr::deferred_clear(envir = envir)
  if (!is.null(attr(envir, "handlers"))) {
    attr(envir, "handlers") <- NULL   # or set to list(), see note below
  }

  # withr::deferred_clear(envir = envir)
}

.spaceTmpChar <- "spAcE"

.message$noSimilarCacheTxt <- function(functionName) {
  paste0("There is no similar item in the cachePath ",
         if (!is.null(functionName))
           paste0("of ",  .messageFunctionFn(functionName), " ") else "")
}

.message$defunct <- function(arg)
  paste0(arg, " is a defunct argument; please remove it from this Cache call")



.message$CacheTimings <- function(verbose) {
  if (verbose > 3) {
    assign("cacheTimings", .reproEnv$verboseTiming, envir = .reproEnv)
    messageDF(.reproEnv$verboseTiming, colour = "blue", verbose = verbose, verboseLevel = 3)
    messageCache("This object is also available from .reproEnv$cacheTimings",
                 verbose = verbose, verboseLevel = 3
    )
    if (exists("verboseTiming", envir = .reproEnv)) {
      rm("verboseTiming", envir = .reproEnv)
    }
  }
}

.message$CacheRequiresFUNtxt <- function() {
  "Cache requires the FUN argument"
}

messageStripColor <- function(o)
  gsub("\033.[[:digit:]]{2}[[:alpha:]]", "", o)

.txtUnableToAccessIndex <- "unable to access index"

cliCol <- function(col) {
  if (is.function(col)) # `messageColour*` options may hold a colour function directly
    return(col)
  if (!startsWith(col, "col_"))
    col <- paste0("col_", col)
  getFromNamespace(col, asNamespace("cli"))
}
# cliCol <- function(col) {
#   if (!startsWith(col, "col_")) {
#     repNS <- asNamespace("reproducible")
#     if (exists(col, envir = repNS))
#       return(get(col, envir = repNS))
#     col <- paste0("col_", col)
#   }
#   getFromNamespace(col, asNamespace("cli"))
#
# }

paddDFInitial <- function(outMess, rows = 1:2, .spaceTmpChar, colour) {
  for (r in rows) {
    if (isTRUE(grepl(" +", outMess[r]))) {
      numInitialSpaces <- length(gregexpr(" ", strsplit(outMess[r], split = "\\S")[[1]][1])[[1]])
      # Has the "class" 2nd row
      outMess[r] <- gsub("^ +", paste(rep(.spaceTmpChar, numInitialSpaces), collapse = ""), outMess[r])
    }
  }
  outMess
}


._prepInputsMetadata <- "._prepInputsMetadata"


.txtDownloadFailedFn <- function(pkg)
  paste0("Download failed; try rerunning after installing ", pkg, " package.")

.txtBrowserChallenge <- paste0(
  "The server requires a web browser (a Cloudflare browser check) and refuses ",
  "scripted downloads; this cannot be fixed from R.")

.txtHashMismatch <- "two downloads of it gave different bytes"

singularPlural <- function (singPlur, l, v) {
  if (!missing(l)) {
    out <- singPlur[(length(l) > 1) + 1]
  }
  if (!missing(v)) {
    out <- singPlur[(v > 1) + 1]
  }
  out
}

isAre <- function (l, v) {
  singularPlural(c("is", "are"), l, v)
}


.txtPreDigest <- "preDigest"

.message$BecauseOfLossOfColumn <- function(targetFileWithDP) {
  paste0("Because of loss of column, resaving the same object as an RDS ",
         "file at: \n", targetFileWithDP, "\nIt will have to be loaded with
                    `readRDS('",targetFileWithDP,"') |> sf::st_as_sf()`")
}

.message$dashes <- "----------------------"

.message$NoPrefix <- "._noPrefix"

# colr <- function(..., digit = 32) paste0("\033[", digit, "m", paste0(...), "\033[39m")
# purple <- function(...) colr(..., digit = "38;5;129m")
# black <- function(...) colr(..., digit = 30)
# green2 <- function(...) colr(..., digit = 38)
# cyan <- function(...) colr(..., digit = 29)
# red <- function(...) colr(..., digit = 31)
# green <- function(...) colr(..., digit = 32)
# yellow <- function(...) colr(..., digit = 33)
# blue <- function(...) colr(..., digit = 34)
# turquoise <- function(...) colr(..., digit = 36)
# greyLight <- function(...) colr(..., digit = 90)


# cli::ansi_trimws is too slow. This is a copilot rewrite
# ansi_trimws_pureR <- function(x, which = c("both", "left", "right")) {
#   if (!is.character(x)) x <- as.character(x)
#   which <- match.arg(which)
#
#   # Ensure UTF-8
#   x <- enc2utf8(x)
#   if (!length(x)) return(x)
#
#   # Regex to remove ANSI escape sequences
#   ansi_regex <- "\033\\[[0-9;]*[A-Za-z]"
#
#   # Strip ANSI for whitespace detection
#   xs <- gsub(ansi_regex, "", x, perl = TRUE)
#   nxs <- nchar(xs)
#
#   # Compute left/right trims
#   sl <- if (which %in% c("both", "left")) nxs - nchar(sub("^\\s+", "", xs)) else integer(length(x))
#   rl <- if (which %in% c("both", "right")) nxs - nchar(sub("\\s+$", "", xs)) else integer(length(x))
#
#   # Vectorized substring
#   if (any(sl > 0L | rl > 0L)) {
#     start <- 1L + sl
#     end <- nchar(x) - rl
#     x <- substring(x, start, end)
#   }
#
#   x
# }
