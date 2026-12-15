################################################################################
#' Convert numeric to character with padding
#'
#' This will pad floating point numbers, right or left. For integers, either class
#' integer or functionally integer (e.g., 1.0), it will not pad right of the decimal.
#' For more specific control or to get exact padding right and left of decimal,
#' try the `stringi` package. It will also not do any rounding. See examples.
#'
#' @param x numeric. Number to be converted to character with padding
#'
#' @param padL numeric. Desired number of digits on left side of decimal.
#'              If not enough, `pad` will be used to pad.
#'
#' @param padR numeric. Desired number of digits on right side of decimal.
#'              If not enough, `pad` will be used to pad.
#'
#' @param pad character to use as padding (`nchar(pad) == 1` must be `TRUE`).
#'
#' @return Character string representing the filename.
#'
#' @author Eliot McIntire and Alex Chubaty
#' @export
#' @rdname paddedFloatToChar
#' @importFrom fpCompare %==%
#'
#' @examples
#' paddedFloatToChar(1.25)
#' paddedFloatToChar(1.25, padL = 3, padR = 5)
#' paddedFloatToChar(1.25, padL = 3, padR = 1) # no rounding, so keeps 2 right of decimal
paddedFloatToChar <- function(x, padL = ceiling(log10(x + 1)), padR = 3, pad = "0") {
  xf <- x %% 1
  numDecimals <- nchar(gsub("(.*)(\\.)|([0]*$)", "", xf))
  newPadR <- ifelse(xf %==% 0, 0, pmax(numDecimals, padR))
  xFCEnd <- sprintf(paste0("%0", padL + newPadR + 1 * (newPadR > 0), ".", newPadR, "f"), x)
  return(xFCEnd)
}

################################################################################
#' Pad a pair of start and end years to a common width
#'
#' A convenience wrapper around [paddedFloatToChar()] for the common case of a
#' two-element `c(start, end)` vector of simulation years, where both elements
#' must be padded to the *same* width so that the resulting filenames sort
#' correctly. That width is taken from the end year, i.e. the larger of the two.
#'
#' @param years numeric of length 2, giving the start and end years.
#'
#' @return A list with elements `padL` (the common width), and `start` and
#'   `end`, the two years as padded character strings.
#'
#' @author Eliot McIntire
#' @export
#' @rdname padYears
#'
#' @examples
#' padYears(c(2011, 2100))
#' padYears(c(1, 100)) # both padded to 3 characters
padYears <- function(years) {
  padL <- ceiling(log10(years[2] + 1))
  list(
    padL = padL,
    start = paddedFloatToChar(years[1], padL = padL),
    end = paddedFloatToChar(years[2], padL = padL)
  )
}

#' Add a prefix or suffix to the basename part of a file path
#'
#' Prepend (or postpend) a filename with a prefix (or suffix).
#' If the directory name of the file cannot be ascertained from its path,
#' it is assumed to be in the current working directory.
#'
#' @param f       A character string giving the name/path of a file.
#' @param prefix  A character string to prepend to the filename.
#' @param suffix  A character string to postpend to the filename.
#'
#' @author Jean Marchal and Alex Chubaty
#' @export
#' @return
#' A character string or vector with the prefix pre-pended or suffix post-pended
#' on the `basename` of the `f`, before the file extension.
#' @rdname prefix
#'
#' @examples
#' # file's full path is specified (i.e., dirname is known)
#' myFile <- file.path("~/data", "file.tif")
#' .prefix(myFile, "small_") ## "/home/username/data/small_file.tif"
#' .suffix(myFile, "_cropped") ## "/home/username/data/myFile_cropped.shp"
#'
#' # file's full path is not specified
#' .prefix("myFile.shp", "small") ## "./small_myFile.shp"
#' .suffix("myFile.shp", "_cropped") ## "./myFile_cropped.shp"
#'
.prefix <- function(f, prefix = "") {
  file.path(dirname(f), paste0(prefix, basename(f)))
}

#' @export
#' @name suffix
#' @rdname prefix
.suffix <- function(f, suffix = "") {
  file.path(dirname(f), paste0(
    filePathSansExt(basename(f)), suffix,
    ".", fileExt(f)
  ))
}

#' Get a unique name for a given study area
#'
#' Digest a spatial object to get a unique character string (hash) of the study area.
#' Use `.suffix()` to append the hash to a filename,
#' e.g., when using `filename2` in `prepInputs`.
#'
#' @param studyArea Spatial object.
#' @param ... Other arguments (not currently used)
#' @param notSupplied `NULL` (the default) or the name of the setting this hash stands in for,
#'   e.g. `".studyAreaName"`. If given, a message says that setting was not supplied, names
#'   the object that was hashed as it was written in the call (e.g. `sim$studyArea`), and
#'   gives the hash. Must be named in full.
#'
#' @export
#' @return
#' A character string using the `.robustDigest` of the `studyArea`. This is only intended
#' for use with spatial objects.
#' @examples
#' studyAreaName("Ontario")
#' ## in a module, when the user did not set .studyAreaName:
#' ## P(sim)$.studyAreaName <- studyAreaName(sim$studyArea, notSupplied = ".studyAreaName")
setGeneric("studyAreaName", function(studyArea, ..., notSupplied = NULL) {
  out <- standardGeneric("studyAreaName")
  ## here, not in a method: inside a method substitute() gives only `studyArea`
  if (!is.null(notSupplied))
    messageColoured("`", notSupplied, "` not supplied; using a hash of `",
                    deparse1(substitute(studyArea)), "`: ", out,
                    verbose = getOption("reproducible.verbose", 1))
  out
})

# @export
# @rdname studyAreaName
# setMethod(
#   "studyAreaName",
#   signature = "SpatialPolygonsDataFrame",
#   definition = function(studyArea, ...) {
#     studyArea <- studyArea[, -c(1:ncol(studyArea))]
#     studyArea <- as(studyArea, "SpatialPolygons")
#     studyAreaName(studyArea, ...)
# })

#' @export
#' @rdname studyAreaName
setMethod(
  "studyAreaName",
  signature = "character",
  definition = function(studyArea, ...) {
    sort(studyArea) ## ensure consistent hash for same subset of study area names
    .robustDigest(studyArea, algo = "xxhash64") ## TODO: use `...` to pass `algo`
  }
)

#' @export
#' @rdname studyAreaName
setMethod(
  "studyAreaName",
  signature = "ANY",
  definition = function(studyArea, ...) {
    if (inherits(studyArea, "sf")) {
      .requireNamespace("sf", stopOnFALSE = TRUE)
      studyArea <- sf::st_geometry(studyArea)
    } else if (inherits(studyArea, "SpatialPolygonsDataFrame")) {
      studyArea <- studyArea[, -c(seq_len(ncol(studyArea)))]
      studyArea <- as(studyArea, "SpatialPolygons")
      studyAreaName(studyArea, ...)
    } else if (!(inherits(studyArea, "Spatial") || inherits(studyArea, "sfc") ||
                 inherits(studyArea, "SpatVector") || is.character(studyArea))) {
      stop("studyAreaName expects a spatialClasses object (or character vector)")
    }
    .robustDigest(studyArea, algo = "xxhash64") ## TODO: use `...` to pass `algo`
  }
)

#' Identify which formals to a function are not in the current `...`
#'
#' Advanced use.
#'
#' @keywords internal
#' @export
#' @return
#' A list of the formals of the `fun` that are missing from the `...` or `dots`.
#'
#' @param fun A function
#' @param ... The ... from inside a function. Will be ignored if `dots` is
#'        provided explicitly.
#' @param dots Optional. If this is provided via say `dots = list(...)`,
#'             then this will cause the `...` to be ignored.
#' @param formalNames Optional character vector. If provided then it will override the `fun`
.formalsNotInCurrentDots <- function(fun, ..., dots, formalNames, signature = character()) {
  if (is.character(fun)) {
    fun <- get(fun, mode = "function", envir = parent.frame())
  }

  if (missing(formalNames)) {
    if (isS4(fun)) {
      forms <- methodFormals(fun, signature = signature, envir = parent.frame())
      formalNames <- names(forms)
    } else {
      formalNames <- names(formals(fun))
    }
  }

  if (!missing(dots)) {
    out <- names(dots)[!(names(dots) %in% formalNames)]
  } else {
    out <- ...names()[!(...names() %in% formalNames)]
  }
  out
}

#' @keywords internal
rndstr <- function(n = 1, len = 8) {
  unlist(lapply(character(n), function(x) {
    x <- paste0(sample(c(0:9, letters, LETTERS),
                       size = len,
                       replace = TRUE
    ), collapse = "")
  }))
}

#' Alternative to `interactive()` for unit testing
#'
#' This is a suggestion from
#' <https://github.com/MangoTheCat/blog-with-mock/blob/master/Blogpost1.Rmd>
#' as a way to test interactive code in unit tests. Basically, in the unit tests,
#' we use `testthat::with_mock`, and inside that we redefine `isInteractive`
#' just for the test. In all other times, this returns the same things as
#' `interactive()`.
#' @keywords internal
isInteractive <- function() interactive()

#' A version of `base::basename` that is `NULL` resistant
#'
#' @return
#' `NULL` if x is `NULL`, otherwise, as `basename`.
#'
#' @param x A character vector of paths
#' @export
#' @return Same as [base::basename()]
#' @examples
#' basename2(NULL)
#' basename2("/home/user/file.txt")
#'
basename2 <- function(x) {
  if (is.null(x)) {
    NULL
  } else {
    basename(x)
  }
}

#' A wrapper around `try` that retries on failure
#'
#' This is useful for functions that are "flaky", such as `curl`, which may fail for unknown
#' reasons that do not persist.
#'
#' @details
#' Based on <https://github.com/jennybc/googlesheets/issues/219#issuecomment-195218525>.
#'
#' @param expr     An expression to run, i.e., `rnorm(1)`, similar to what is passed to `try`
#' @param retries  Numeric. The maximum number of retries.
#' @param envir    The environment in which to evaluate the quoted expression, default
#'   to `parent.frame(1)`
#' @param exponentialDecayBase Numeric > 1.0. The delay between
#'   successive retries will be `runif(1, min = 0, max = exponentialDecayBase ^ i - 1)`
#'   where `i` is the retry number (i.e., follows `seq_len(retries)`)
#' @param silent   Logical indicating whether to `try` silently.
#' @param exprBetween Another expression that should be run after a failed attempt
#'   of the `expr`. This should return a named list, where the names indicate the object names
#'   to update in the main expr, and the return value is the new value. (previous versions allowed
#'   a non-list return, but where the final line had to be an assignment operator,
#'   specifying what object (that is used in `expr`) will be updated prior to running
#'   the `expr` again. For backwards compatibility, this still works).
#' @param messageFn A function for messaging to console. Defaults to `message`
#'
#' @return
#' As with `try`, so the successfully returned `return()` from the `expr` or a `try-error`.
#'
#' @examples
#' # retries a flaky expression; here it simply succeeds on the first try
#' retry(rnorm(1), retries = 3)
#'
#' @export
retry <- function(expr, envir = parent.frame(), retries = 5,
                  exponentialDecayBase = 1.3, silent = TRUE,
                  exprBetween = NULL, messageFn = message) {
  if (exponentialDecayBase < 1) {
    stop("exponentialDecayBase must be equal to or greater than 1")
  }
  hasRutils <- .requireNamespace("R.utils", stopOnFALSE = FALSE, messageStart = "")

  for (i in seq_len(retries)) {
    exprSub <- substitute(expr) # Have to deal with case where expr is already quoted
    # if (!(is.call(expr) || is.name(expr))) warning("expr is not a quoted expression")

    if ( hasRutils) {
      # wrap the expr with R.utils::withTimeout
      expr2 <- append(append(list(R.utils::withTimeout), exprSub),
                      list(timeout = getOption("reproducible.timeout", 12000), onTimeout = "error"))
      exprSub <- as.call(expr2)
    }

    result <- try(silent = silent,
                  expr = withCallingHandlers({
                    res <- eval(exprSub, envir = envir)
                    if (is.call(res))
                      if (is.call(expr))
                        res <- eval(res, envir = envir)
                    res
                  },
                  error = function(e) {
                    if (!hasRutils) {
                      message("If the download stalls/stalled, please interrupt this function ",
                              "then install R.utils, then rerun this prepInputs/preProcess. This ",
                              "function will then use `R.utils::withTimeout`, which will cause an error ",
                              "sooner")
                    }
                  })
    )

    if (inherits(result, "try-error")) {
      if (!is.null(exprBetween)) {
        finalPart <- length(format(exprBetween))

        # The expression is different if it is 1 line vs >1 line
        exprBetweenTail <- if (finalPart > 1) {
          finalPart <- length(exprBetween)
          exprBetween[[finalPart]]
        } else {
          exprBetween
        }
        # if (!identical(as.character(exprBetweenTail)[[1]], "<-"))
        #   stop("exprBetween must have an assignment operator <- with a object on",
        #        "the LHS that is used on the RHS of expr ")
        objName <- as.character(exprBetweenTail[[2]])
        result1 <-
          try(expr = eval(exprBetween, envir = envir), silent = silent)
        if (is.list(result1)) {
          if (!is.null(names(result1))) {
            objName <- names(result1)
          } else {
            stop("The return object from exprBetween must be a named list, with names being objects to overwrite")
          }
        } else {
          result1 <- list(result1)
          names(result1) <- objName
        }

        lapply(objName, function(objNam) assign(objNam, result1[[objNam]], envir = envir))
      }
      backoff <- sample(1:1000 / 1000, size = 1) * (exponentialDecayBase^i - 1)
      if (backoff > 3) {
        messageFn("Waiting for ", round(backoff, 1), " seconds to retry; the attempt is failing")
      }
      Sys.sleep(backoff)
    } else {
      if (exists("result1", inherits = FALSE)) {
        messageFn("    ...fixed!")
      }
      break
    }
  }

  if (inherits(result, "try-error")) {
    stop(result, "\nFailed after ", retries, " attempts.")
  } else {
    return(result)
  }
}

#' @keywords internal
isCI <- function() {
  as.logical(Sys.getenv("CI"))
}

#' Test whether system is Windows
#'
#' This is used so that unit tests can override this using `testthat::with_mock`.
#' @keywords internal
isWindows <- function() identical(.Platform$OS.type, "windows")

#' Test whether system is unix-alike (macOS, Linux, BSD, ...)
#'
#' `.Platform$OS.type` is only ever "unix" or "windows", so this is the exact
#' complement of [isWindows()]. Provided as a helper so tests can override it
#' with `testthat::local_mocked_bindings()`, which is impossible when the check
#' is written inline against `.Platform`.
#' @keywords internal
isUnix <- function() identical(.Platform$OS.type, "unix")

#' Test whether system is Linux specifically
#'
#' Distinct from [isUnix()], which is TRUE on macOS too. Use `isUnix()` where
#' something needs any unix-alike, and this where it must be Linux -- e.g. the
#' `futurePlan` and forking paths, which are enabled on Linux only.
#' @keywords internal
isLinux <- function() {
  Sys.info()[["sysname"]] |>
    tolower() |>
    identical("linux")
}

#' @keywords internal
isMac <- function() {
  Sys.info()[["sysname"]] |>
    tolower() |>
    identical("darwin")
}

#' Provide standard messaging for missing package dependencies
#'
#' This provides a standard message format for missing packages, e.g.,
#' detected via `requireNamespace`.
#'
#' @export
#'
#' @return
#' A logical or stop if the namespace is not available to be loaded.
#'
#' @param pkg Character string indicating name of package required
#' @param minVersion Character string indicating minimum version of package
#'   that is needed
#' @param messageStart A character string with a prefix of message to provide
#' @param stopOnFALSE Logical. If `TRUE`, this function will create an
#'   error (i.e., `stop`) if the function returns `FALSE`; otherwise
#'   it simply returns `FALSE`
.requireNamespace <- function(pkg = "methods", minVersion = NULL,
                              stopOnFALSE = FALSE,
                              messageStart = NULL) {
  need <- FALSE
  if (!requireNamespace(pkg, quietly = TRUE)) {
    need <- TRUE
  } else {
    if (!is.null(minVersion)) {
      if (isTRUE(packageVersion(pkg) < minVersion)) {
        need <- TRUE
      }
    }
  }

  if (need) { # separate these so it is faster
    if (isTRUE(stopOnFALSE)) {
      stop(.message$RequireNamespaceFn(pkg, messageExtra = messageStart, minVersion = minVersion))
    }
  }
  !need
}

## TODO: why not use the original funs below? why copy them?
## This is directly from tools::file_path_sans_ext
filePathSansExt <- function(x) {
  sub("([^.]+)\\.[[:alnum:]]+$", "\\1", x)
}

## This is directly from tools::file_ext
fileExt <- function(x) {
  pos <- regexpr("\\.([[:alnum:]]+)$", x)
  ifelse(pos > -1L, substring(x, pos + 1L), "")
}

isDirectory <- function(pathnames, mustExist = TRUE, probe = FALSE,
                        verbose = getOption("reproducible.verbose", 1)) {
  keep <- is.character(pathnames)
  if (length(pathnames) == 0) {
    return(logical())
  }
  if (isFALSE(keep)) stop("pathnames must be character")
  origPn <- pathnames
  if (isTRUE(mustExist)) {
    pathnames <- normPath(pathnames[keep])
    id <- dir.exists(pathnames)
    id[id] <- file.info(pathnames[id])$isdir
  } else {
    if (isGoogleID(pathnames) || isGoogleDriveURL(pathnames)) {
      id <- isGoogleDriveDirectory(pathnames)
    } else {
      id <- grepl("/$|\\\\$", pathnames)
      # A trailing slash is a positive signal, never a negative one: plenty of
      #   directory urls are written without it. `probe = TRUE` asks the server
      #   about the ones that look like they could be a directory. Off by
      #   default so this stays a cheap, offline predicate for every other
      #   caller.
      if (isTRUE(probe)) {
        maybe <- !id & grepl("^[a-z][a-z0-9+.-]*://", pathnames)
        if (any(maybe))
          id[maybe] <- vapply(pathnames[maybe], .remoteDirProbe, logical(1),
                              verbose = verbose, USE.NAMES = FALSE)
      }
    }
  }
  names(id) <- origPn
  id
}

isGoogleDriveDirectory <- function(url) {
  isFold <- grepl("folders", url)
  if (isFold %in% FALSE && is(url, "drive_id")) {
    # second check if it is just a google id
    driveMeta <- .gdriveRetry(googledrive::drive_get(url))
    isFold <- isGoogleDriveDirectoryFromTibble(driveMeta)
  }
  isFold
}

isGoogleDriveDirectoryFromTibble <- function(tib) {
  if (tib$drive_resource[[1]]$mimeType == "application/vnd.google-apps.folder") {
    isFold <- TRUE
  } else {
    isFold <- FALSE
  }
  isFold
}

isFile <- function(pathnames) {
  keep <- is.character(pathnames)
  if (isFALSE(keep)) stop("pathnames must be character")
  origPn <- pathnames
  pathnames <- normPath(pathnames[keep])
  iF <- file.exists(pathnames)
  iF[iF] <- !file.info(pathnames[iF])$isdir
  names(iF) <- origPn
  iF
}

methodFormals <- function(fun, signature = character(), envir = parent.frame()) {
  if (is.character(fun)) {
    fun <- get(fun, mode = "function", envir = envir)
  }

  fdef <- getGeneric(fun)
  method <- selectMethod(fdef, signature)
  genFormals <- base::formals(fdef)
  b <- body(method)
  if (is(b, "{") && is(b[[2]], "<-") && identical(b[[2]][[2]], as.name(".local"))) {
    local <- eval(b[[2]][[3]])
    if (is.function(local)) {
      return(formals(local))
    }
    warning("Expected a .local assignment to be a function. Corrupted method?")
  }
  genFormals
}

## Readers and writers of the cache's own file formats (extension, fun, saveFun, type). Fixed, so
## loadFile() uses this rather than .fileExtsKnown(), which costs ~2 ms a call.
.cacheFileFuns <- function() {
  rbind(
    c(.rdsFormat, "base::readRDS", "base::saveRDS", "binary"),
    c(.qsFormat, "qs::qread", "qs::qsave", .qsFormat),
    c(.qs2Format, "qs2::qs_read", "qs2::qs_save", .qs2Format)
  )
}

.fileExtsKnown <- function() {
  if (requireNamespace("sf", quietly = TRUE) && requireNamespace("DBI", quietly = TRUE)) {
    shpFile <- getOption("reproducible.shapefileRead", "sf::st_read")
  } else {
    shpFile <- "terra::vect"
    if (identical(getOption("reproducible.shapefileRead"), "sf::st_read")) {
      options("reproducible.shapefileRead" = shpFile)
    } # can't use sf::st_read
  }
  griddedFile <- getOption("reproducible.rasterRead", "terra::rast")
  griddedFileSave <- ""
  shpFileSave <- ""
  if (griddedFile %in% "terra::rast") {
    griddedFileSave <- "terra::writeRaster"
  }
  if (griddedFile %in% "raster::raster") {
    griddedFileSave <- "terra::writeRaster"
  }
  if (shpFile %in% "sf::st_read") {
    shpFileSave <- "sf::st_write"
  }

  if (shpFile %in% "terra::vect") {
    shpFileSave <- "terra::writeVector"
  }

  df <- data.frame(
    rbind(
      .cacheFileFuns(),
      cbind(
        c("asc", "grd", "tif"), griddedFile, griddedFileSave,
        rasterType(rasterRead = griddedFile)
      ),
      cbind(
        c("shp", "gdb"), shpFile, shpFileSave,
        vectorType(vectorRead = shpFile)
      )
    )
  )

  sfCanRead <- c("bna","csv", "e00", "gdb", "geojson", "gml", "gmt", "gpkg", "gps",
    "gtm", "gxt", "jml", "map", "mdb", "nc", "ods", "osm", "pbf", "shp", "sqlite",
    "vdv")#, "xls", "xlsx" )
  sfFun <- shpFile
  sfSaveFun <- shpFileSave
  type = "sf"
  colnames(df) <- c("extension", "fun", "saveFun", "type")
  df2 <- data.frame(sfCanRead, sfFun, sfSaveFun, type)
  colnames(df2) <- c("extension", "fun", "saveFun", "type")
  df <- rbind(df, df2)

  colnames(df) <- c("extension", "fun", "saveFun", "type")
  df
}

#' A helper to `getOption("reproducible.rasterRead")`
#' @export
#' @param ... Passed to the function parsed and evaluated from
#'   `getOption("reproducible.rasterRead")`
#'
#' @return
#' A function, that will be the evaluated, parsed character
#' string, e.g., `eval(parse(text = "terra::rast"))`
#' @examplesIf requireNamespace("terra", quietly = TRUE)
#' # returns the function named by getOption("reproducible.rasterRead")
#' rr <- getOption("reproducible.rasterRead")
#' rr
rasterRead <- function(...) {
  eval(parse(text = getOption("reproducible.rasterRead")))(...)
}

rasterType <- function(nlayers = 1,
                       rasterRead = getOption("reproducible.rasterRead", "terra::rast")) {
  # This does not have to fail if `raster` is not installed because this function may be
  #    called with .fileExtsKnown(), even if no gridded object is being used
  if (is.character(rasterRead)) {
    if (identical("terra::rast", rasterRead)) {
      if (.requireNamespace("terra")) rasterRead <- eval(parse(text = rasterRead)) else ""
    }
    if (identical("raster::raster", rasterRead) ||
        identical("raster::stack", rasterRead) ||
        identical("raster::brick", rasterRead)) {
      rasterRead <- if (.requireNamespace("raster")) eval(parse(text = rasterRead)) else ""
    } else {
      ""
    }
  }

  if (!is.character(rasterRead)) {
    rasterRead <- if (identical(rasterRead, terra::rast)) {
      "SpatRaster"
    } else if (nlayers == 1) "RasterLayer" else "RasterStack"
  }
  rasterRead
}

vectorType <- function(vectorRead = getOption("reproducible.shapefileRead", "sf::st_read")) {
  needRasterPkg <- FALSE
  vectorReadSubs <- substitute(vectorRead)
  if (any(grepl("^shapefile$", vectorReadSubs))) {
    .requireNamespace("raster", stopOnFALSE = TRUE)
    needRasterPkg <- TRUE
  }
  if (is.character(vectorRead)) {
    if (endsWith(suffix = "shapefile", vectorRead)) {
      if (.requireNamespace("raster", stopOnFALSE = TRUE)) {
        needRasterPkg <- TRUE
      }
    }
    vectorRead <- if (.requireNamespace("terra") || .requireNamespace("sf") || .requireNamespace("sp")) {
      eval(parse(text = vectorRead))
    } else {
      ""
    }
  }
  if (!is.character(vectorRead)) {
    isTerra <- try(.requireNamespace("terra"), silent = TRUE)
    isTerra2 <- if (isTRUE(isTerra)) identical(vectorRead, terra::vect) else FALSE
    isSF <- try(.requireNamespace("sf"), silent = TRUE)
    isSF2 <- if (isTRUE(isSF)) identical(vectorRead, sf::st_read) else FALSE

    vectorRead <- if (isTerra2) {
      if (isTerra %in% FALSE) .requireNamespace("terra", stopOnFALSE = TRUE)
      "SpatVector"
    } else if (needRasterPkg) {
      .requireNamespace("raster", stopOnFALSE = TRUE)
      "SpatialPolygons"
    } else if (isTRUE(isSF2)) {
      if (isSF %in% FALSE) .requireNamespace("sf", stopOnFALSE = TRUE)
      "sf"
    } else {
      stop("No vector read options available (")
    }
  }
  vectorRead
}

#' Set seed with a random value using Sys.time()
#'
#' This will set a random seed.
#' @export
#' @param set.seed Logical. If `TRUE`, the default, then the function will call
#' `set.seed` internally with the new random seed.
#' @details
#' This function uses 6 decimal places of `Sys.time()`, i.e., microseconds. Due to
#' integer limits, it also truncates at 1000 seconds, so there is a possibility that
#' this will be non-unique after 1000 seconds (at the microsecond level). In
#' tests, this showed no duplicates after 1e7 draws in a loop, as expected.
#'
#' @note
#' This function does not appear to be as reliable on R <= 4.1.3
#'
#' @return
#' This will return the new seed invisibly. However, this is also called for
#' its side effects, which is a new seed set using `set.seed`
set.randomseed <- function(set.seed = TRUE) {
  digits <- 9
  newSeed <- as.numeric(Sys.time()) * 10^(digits - 3) # microseconds
  newSeed <- as.integer(round(newSeed, -digits) - newSeed)
  if (isTRUE(set.seed)) {
    set.seed(newSeed)
  }
  return(invisible(newSeed))
}

# This used to be in helper-allEqual.R --> one of the tests couldn't find it
getDataFn <- function(...) {
  if (requireNamespace("geodata", quietly = TRUE)) {
    suppressWarningsSpecific(
      {
        geodata::gadm(...)
      },
      falseWarnings = "getData will be removed in a future version of raster"
    )
  } else {
    stop("dependency package 'geodata' is not installed.\n",
         "Try `install.packages('geodata', repos = 'https://predictiveecology.r-universe.dev/')`")
  }
}

milliseconds <- function(time = Sys.time()) {
  tt <- as.numeric(time)
  rnd <- round(tt, -5)
  (tt - rnd) * 1000
}

layerNamesDelimiter <- "_%%_"

#' Checks for existed of a url or the internet using <https://CRAN.R-project.org>
#'
#' A lightweight function that may be less reliable than more purpose built solutions
#' such as checking a specific web page using `RCurl::url.exists`. However, this is
#' slightly faster and is sufficient for many uses.
#'
#' @return Logical, `TRUE` if internet site exists, `FALSE` otherwise
#'
#' @keywords internal
#' @name internetExists
#' @rdname internetExists
internetExists <- function() {
  # urlExists("https://CRAN.R-project.org")
  urlExists("https://www.google.com")
}

#' @rdname internetExists
#' @export
#' @name urlExists
#' @param url A url of the form `https://...` to test for existence.
#' @return Logical, `TRUE` if internet site exists, `FALSE` otherwise.
urlExists <- function(url) {
  con <- url(url)
  on.exit(try(close(con), silent = TRUE), add = TRUE)
  a <- try(suppressWarnings(readLines(con, n = 1)), silent = TRUE)
  !is(a, "try-error")
}


.addSlashNToAllButFinalElement <- function(mess) {
  if (length(mess) > 1)
    mess[1:(length(mess)-1)] <- paste0(mess[1:(length(mess)-1)], "\n")
  mess
}

prefixCacheId <- function(cacheId) {
  if (is.null(cacheId))
    character()
  else
    paste0(cacheId, "_")
}

#' Extract the cache id of an object
#'
#' Any object that was returned from the Cache or was calculated as part of a
#' Cache call will have an attribute, `tags` and an entry with `cacheId:` prefix.
#' This is a lightweight helper to extract that `cacheId`.
#'
#' @param obj Any R object
#'
#' @return The `cacheId` if this was part of a `Cache` call. Otherwise `NULL`
#'
#' @examples
#' # An object that was never Cached has no cacheId
#' cacheId(1:10)
#'
#' @export
cacheId <- function(obj) {
  whHasCacheId <- which(grepl("cacheId:", attr(obj, "tags")))
  if (any(whHasCacheId))
    gsub("cacheId:", "", attr(obj, "tags")[whHasCacheId])
  else
    NULL
}

#' Count Active Threads Based on CPU Usage
#'
#' This function counts the number of active system processes (threads) that
#' match a given pattern and exceed a specified minimum CPU usage threshold. It
#' works on Unix-like systems (e.g., Linux, macOS) and does not support Windows.
#'
#' @param pattern A character string used to filter process lines. Only
#'   processes whose command line matches this pattern will be considered.
#'   Default is `""` (matches all).
#' @param minCPU A numeric value specifying the minimum CPU usage (in percent)
#'   for a process to be considered active. Default is `50`.
#'
#' @return An integer representing the number of active threads matching the
#'   pattern and exceeding the CPU usage threshold. Returns `NULL` with a
#'   message if run on Windows.
#'
#' @examplesIf !identical(.Platform$OS.type, "windows")
#' detectActiveCores(pattern = "R", minCPU = 30)
#'
#' @note This function uses the `ps -ef` system command and regular expressions
#'   to parse CPU usage. It may not be portable across all Unix variants.
#'
#' @export
detectActiveCores <- function(pattern = "", minCPU = 50) {
  if (!isWindows()) {
    ## gate on the binary, not the OS: system(intern = TRUE) *errors* when the
    ## command is absent, and `ps` is not guaranteed on every unix (minimal
    ## containers omit procps). Same failure mode that took `apt` to CRAN.
    if (!nzchar(Sys.which("ps"))) {
      message("`ps` not found; cannot detect active cores")
      return(0L)
    }
    a0 <- system("ps -ef", intern = TRUE)[-1]
    a4 <- grep(pattern, a0, value = TRUE)
    a5 <- gsub("^.*[[:digit:]]* [[:digit:]]* ([[:digit:]]{1,3}) .*$",
               "\\1", a4)
    sum(as.numeric(a5) > minCPU)
  } else {
    message("Does not work on Windows")
  }
}

# ---------------------------------------------------------------------------
# Backwards-compatible accessors for the destinationPathShared / inputPaths option pair.
# The canonical names are reproducible.destinationPathShared and
# reproducible.destinationPathSharedRecursive (matching the prepInputs naming family).
# The old names (reproducible.inputPaths, reproducible.inputPathsRecursive) are
# still accepted: if the new name is NULL but the old name is set, the old value
# is used and a one-time deprecation message is emitted.
# ---------------------------------------------------------------------------

# One-shot per-session deprecation messaging. `.pkgEnv$.deprecMsgEmitted`
# accumulates the option names whose deprecation message has already fired,
# so subsequent calls in the same R session stay silent regardless of how
# many times the getter is invoked from inside the preProcess pipeline.
.deprecMsgOnce <- function(optName, replacementName) {
  emitted <- .pkgEnv$.deprecMsgEmitted
  if (is.null(emitted)) emitted <- character()
  if (optName %in% emitted) return(invisible())
  message("Option '", optName, "' is deprecated; ",
          "please use '", replacementName, "' instead.")
  .pkgEnv$.deprecMsgEmitted <- c(emitted, optName)
  invisible()
}

# The effective digest version, an integer. `reproducible.digestVersion` is the
# single going-forward control; it supersedes the (still-honoured) booleans
# `reproducible.digestV3` and `reproducible.digestV4`. Resolution order:
#   1. `reproducible.digestVersion`, if set to a valid integer;
#   2. else derived from the superseded booleans (digestV4 = TRUE -> 4;
#      digestV3 = FALSE -> 2);
#   3. else the default, 4.
# Used as `.digestVersion() >= N` at the points that switch digest behaviour
# (>= 3: the hash assembly added in the reproducible package v3.x; >= 4:
# platform-stable sf/SpatVector). N here is the digest-algorithm version, not
# the reproducible package version.
.digestVersion <- function() {
  dv <- getOption("reproducible.digestVersion", NULL)
  if (!is.null(dv)) {
    dv <- suppressWarnings(as.integer(dv)[1])
    if (!is.na(dv)) return(dv)
  }
  if (isTRUE(getOption("reproducible.digestV4", FALSE))) return(4L)
  if (isFALSE(getOption("reproducible.digestV3", TRUE))) return(2L)
  4L
}

#' @keywords internal
.getDestinationPathShared <- function() {
  newVal <- getOption("reproducible.destinationPathShared", NULL)
  if (!is.null(newVal)) return(newVal)
  oldVal <- getOption("reproducible.inputPaths", NULL)
  if (!is.null(oldVal))
    .deprecMsgOnce("reproducible.inputPaths",
                   "reproducible.destinationPathShared")
  oldVal
}

#' @keywords internal
.getDestinationPathSharedRecursive <- function() {
  newVal <- getOption("reproducible.destinationPathSharedRecursive", NULL)
  if (!is.null(newVal)) return(newVal)
  oldVal <- getOption("reproducible.inputPathsRecursive", NULL)
  if (!is.null(oldVal))
    .deprecMsgOnce("reproducible.inputPathsRecursive",
                   "reproducible.destinationPathSharedRecursive")
  # Default is FALSE when neither is set
  if (is.null(oldVal)) FALSE else oldVal
}

## Whether a hard link from `sharedDir` into `destDir` works. Hard links cannot cross
## filesystems, and linkOrCopy() then copies: a full copy in the shared folder plus one in
## every destinationPath, which is worse than no shared folder. Checked with a probe file whose
## name is unique to host, process and call (the RNG is no use: jobs may share a seed).
## Returns `TRUE`, or the name of the step that failed.
.canHardLink <- function(sharedDir, destDir) {
  if (identical(normPath(sharedDir), normPath(destDir))) return(TRUE) # nothing to link
  .pkgEnv$linkProbeCounter <- max(0L, .pkgEnv$linkProbeCounter) + 1L
  probe <- file.path(sharedDir, paste0(".reproducibleLinkProbe_", Sys.info()[["nodename"]], "_",
                                       Sys.getpid(), "_", .pkgEnv$linkProbeCounter))
  linked <- file.path(destDir, basename(probe))
  on.exit(unlink(c(probe, linked)), add = TRUE)
  if (!isTRUE(tryCatch(file.create(probe), warning = function(w) FALSE, error = function(e) FALSE)))
    return("file.create")
  if (!isTRUE(tryCatch(file.link(probe, linked), warning = function(w) FALSE,
                       error = function(e) FALSE)))
    return("file.link")
  TRUE
}

## The shared folder(s) to use for `destinationPath`: `.getDestinationPathShared()`, minus any
## that cannot hard-link into `destinationPath` (other filesystem, or not writable), which are
## warned about once per pair and then treated as if the option were unset. `NULL` if none.
## With `destinationPath = NULL` nothing is checked.
.sharedPathFor <- function(destinationPath = NULL) {
  shared <- .getDestinationPathShared()
  if (is.null(shared) || length(destinationPath) != 1L || is.na(destinationPath) ||
      !nzchar(destinationPath))
    return(shared)
  keep <- vapply(shared, function(sh) {
    ## made first, so the key normalizes the same way now and later (a symlink to a folder
    ## that does not exist yet does not)
    for (d in c(sh, destinationPath)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
    key <- paste(normPath(sh), normPath(destinationPath), sep = " -> ")
    if (is.null(.pkgEnv$sharedLinkOk[[key]])) {
      res <- .canHardLink(sh, destinationPath)
      .pkgEnv$sharedLinkOk[[key]] <- isTRUE(res)
      if (!isTRUE(res))
        warning("hard links from '", sh, "' (reproducible.destinationPathShared) into '",
                destinationPath, "' do not work (different filesystems, a filesystem without ",
                "hard links, or a folder that cannot be written; ",
                if (is.character(res)) res else "the link probe", " failed), so it is not used ",
                "for this destinationPath. Put both on the same filesystem to share downloads.",
                call. = FALSE)
    }
    .pkgEnv$sharedLinkOk[[key]]
  }, logical(1))
  if (any(keep)) shared[keep] else NULL
}

# Deprecated wrappers — to be removed in a future release; preserved only so
# any out-of-tree code that referenced the previous (branch-only) names still
# resolves until callers can be updated.
#' @keywords internal
.getDataPath <- function() .getDestinationPathShared()
#' @keywords internal
.getDataPathRecursive <- function() .getDestinationPathSharedRecursive()
