utils::globalVariables(c(
  "datatype", "expectedFile", "method", "needBuffer", "objName",
  "rasterToMatch", "studyArea", "targetCRS", "to", "touches", "useSAcrs", "V1"
))

#' Download and optionally post-process files
#'
#' @description
#' `r lifecycle::badge("stable")`
#'
#' This function can be used to prepare R objects from remote or local data sources.
#' The object of this function is to provide a reproducible version of
#' a series of commonly used steps for getting, loading, and processing data.
#' This function has two stages: Getting data (download, extracting from archives,
#' loading into R) and post-processing (for `Spatial*` and `Raster*`
#' objects, this is crop, reproject, mask/intersect).
#' To trigger the first stage, provide `url` or `archive`.
#' To trigger the second stage, provide `studyArea` or `rasterToMatch`.
#' See examples.
#'
#' @section Features:
#'
#' | Feature | What it does |
#' |:--------|:-------------|
#' | Any source | Web URL, Google Drive, or a local file or archive: `url`, `archive`, `targetFile`. |
#' | Download once | Reuses the local copy while its checksum matches: Stage 1 below. |
#' | Detect remote changes | Asks the remote (Google Drive md5, HTTP ETag) if the file changed, when `reproducible.checkRemoteHash = TRUE`: [reproducibleOptions]. |
#' | Force a fresh copy | Downloads again and replaces the local copy: `purge = 7`, section `purge`. |
#' | Download ledger | Records the URLs used: [prepInputsLog()] for the session; inside [Cache()] also as tags on the entry, read with [urlLog()]. Option `reproducible.urlLog`. See [prepInputsLog()] for what is recorded and what can be missed, and [logUrlAccess()] to record a download made by other means. |
#' | Archives | Extracts zip and tar files, only what you need: `alsoExtract`. |
#' | Checksums | Records every file in `CHECKSUMS.txt`: `quick`, [Checksums()]. |
#' | Shared downloads | One copy for many projects, hard-linked in: `reproducible.destinationPathShared`. |
#' | Mirrors | Downloads from a mirror instead of the original URL: `reproducible.urlRemap`. |
#' | Parallel downloads | Splits a large mirrored file into ranged parts and retries failed parts: `reproducible.parallel.download`. |
#' | Safe replace | A file being replaced is never missing for other processes reading it: section Re-downloading. |
#' | Any loader | Loads with any function: `fun`, section `fun`. |
#' | Fit to a study area | Crops, reprojects, masks and writes: Stage 2 below, [postProcessTo()]. |
#' | Fast repeats | Wrap in [Cache()] and repeated calls return at once: `useCache`. |
#'
#' @section Stage 1 - Getting data:
#'
#' See [preProcess()] for combinations of arguments.
#'
#'   \enumerate{
#'     \item Download from the web via either `googledrive::drive_download()`,
#'     [utils::download.file()];
#'     \item Extract from archive using [unzip()] or [untar()];
#'     \item Load into R using `terra::rast`,
#'     `sf::st_read`, or any other function passed in with `fun`;
#'     \item Checksumming of all files during this process. This is put into a
#'     \file{CHECKSUMS.txt} file in the `destinationPath`, appending if it is
#'     already there, overwriting the entries for same files if entries already exist.
#'  }
#'
#' @section Stage 2 - Post processing:
#'
#'   This will be triggered if either `rasterToMatch` or `studyArea`
#'   is supplied.
#'
#'   \enumerate{
#'     \item Fix errors. Currently only errors fixed are for `SpatialPolygons`
#'     using `buffer(..., width = 0)`;
#'     \item Crop using [cropTo()];
#'     \item Project using [projectTo()];
#'     \item Mask using [maskTo()];
#'     \item write the file to disk via [writeTo()].
#'    }
#'
#'   NOTE: checksumming does not occur during the post-processing stage, as
#'   there are no file downloads. To achieve fast results, wrap
#'   `prepInputs` with `Cache`.
#'
#' \subsection{postProcessing of `Spat*`, `sf`, `Raster*` and `Spatial*` objects:}{
#'
#'   The following has been DEPRECATED because there are a sufficient number of
#'   ambiguities that this has been changed in favour of `from` and the `*to` family.
#'   See [postProcessTo()].
#'
#'   DEPRECATED: If `rasterToMatch` or `studyArea` are used, then this will
#'   trigger several subsequent functions, specifically the sequence,
#'   *Crop, reproject, mask*, which appears to be a common sequence while
#'   preparing spatial data from diverse sources.
#'   See [postProcess()] documentation section on
#'   *Backwards compatibility with `rasterToMatch` and/or `studyArea` arguments*
#'   to understand various combinations of `rasterToMatch` and/or `studyArea`.
#'  }
#'
#'
#' @section `fun`:
#'
#'  `fun` offers the ability to pass any custom function with which to load
#'  the file obtained by `preProcess` into the session. There are two cases that are
#'  dealt with: when the `preProcess` downloads a file (including via `dlFun`),
#'  `fun` must deal with a file; and, when `preProcess` creates an R object
#'  (e.g., raster::getData returns an object), `fun` must deal with an object.
#'
#'  `fun` can be supplied in three ways: a function, a character string
#'   (i.e., a function name as a string), or an expression.
#'   If a character string or function, is should have the package name e.g.,
#'   `"terra::rast"` or as an actual function, e.g., `base::readRDS`.
#'   In these cases, it will evaluate this function call while passing `targetFile`
#'   as the first argument. These will only work in the simplest of cases.
#'
#'   When more precision is required, the full call can be written and where the
#'   filename can be referred to as `targetFile` if the function
#'   is loading a file. If `preProcess` returns an object, `fun` should be set to
#'   `fun = NA`.
#'
#'   If there is a custom function call, is not in a package, `prepInputs` may not find it. In such
#'   cases, simply pass the function as a named argument (with same name as function) to `prepInputs`.
#'   See examples.
#'   NOTE: passing `fun = NA` will skip loading object into R. Note this will essentially
#'   replicate the functionality of simply calling `preProcess` directly.
#'
#' @section `purge`:
#'
#' In options for control of purging the `CHECKSUMS.txt` file are:
#'
#'   \describe{
#'     \item{`0`}{keep file}
#'     \item{`1`}{delete file in `destinationPath`, all records of downloads need to be rebuilt}
#'     \item{`2`}{delete entry with same `targetFile`}
#'     \item{`4`}{delete entry with same `alsoExtract`}
#'     \item{`3`}{delete entry with same `archive`}
#'     \item{`5`}{delete entry with same `targetFile` & `alsoExtract`}
#'     \item{`6`}{delete entry with same `targetFile`, `alsoExtract` & `archive`}
#'     \item{`7`}{download again: fetch `targetFile`, `archive` and the files extracted
#'       with them afresh, then replace the local copies of each -- in `destinationPath` and,
#'       when `reproducible.destinationPathShared` is set, in the shared stash -- and drop their
#'       entries. The old copies stay in place until each is replaced, so a process reading one
#'       never finds it missing; if the download fails, they are untouched.}
#'   }
#' Values `1` to `6` only remove entries in the `CHECKSUMS.txt`; the entries are then
#'   rebuilt from the files already on disk, so they do not download anything.
#'   When `prepInputs` is called, it will write or append to a (if already exists)
#'   `CHECKSUMS.txt` file.
#'
#' @section Re-downloading:
#'
#' Whether a file is downloaded is decided by the \file{CHECKSUMS.txt} file in
#' `destinationPath`, not by `overwrite`. A file that is missing, or whose checksum does not
#' match its entry, is downloaded again and replaces the local copy (and its copy in
#' `reproducible.destinationPathShared`). A file that matches is kept.
#'
#' To download again on request -- for example because the file at the `url` has changed --
#' pass `purge = 7`. It does this for every local copy of the call's files, including the one
#' in `reproducible.destinationPathShared`, so there is nothing to find and delete by hand.
#'
#' For `http(s)` and Google Drive urls, a local file that has once been matched to the remote
#' is trusted without asking the remote again; set
#' `options(reproducible.checkRemoteHash = TRUE)` to re-check the remote on each call.
#'
#' @param targetFile Character string giving the filename (without relative or
#'   absolute path) to the eventual file
#'   (raster, shapefile, csv, etc.) after downloading and extracting from a zip
#'   or tar archive. This is the file *before* it is passed to
#'   `postProcess`. The internal checksumming does not checksum
#'   the file after it is `postProcess`ed (e.g., cropped/reprojected/masked).
#'   Using `Cache` around `prepInputs` will do a sufficient job in these cases.
#'   See table in [preProcess()].
#'
#' @param archive Optional character string giving the path of an archive
#'   containing `targetFile`, or a vector giving a set of nested archives
#'   (e.g., `c("xxx.tar", "inner.zip", "inner.rar")`). If there is/are (an) inner
#'   archive(s), but they are unknown, the function will try all until it finds
#'   the `targetFile`. See table in [preProcess()]. If it is `NA`,
#'   then it will *not* attempt to see it as an archive, even if it has archive-like
#'   file extension (e.g., `.zip`). This may be useful when an R function
#'   is expecting an archive directly.
#'
#' @param url Optional character string indicating the URL to download from.
#'   If not specified, then no download will be attempted. If not entry
#'   exists in the `CHECKSUMS.txt` (in `destinationPath`), an entry
#'   will be created or appended to. This `CHECKSUMS.txt` entry will be used
#'   in subsequent calls to
#'   `prepInputs` or `preProcess`, comparing the file on hand with the ad hoc
#'   `CHECKSUMS.txt`. See table in [preProcess()].
#'
#' @param alsoExtract Which files to fetch or extract in addition to
#'   `targetFile`. Spatial data rarely arrives as one file -- a shapefile is
#'   five or six, and a raster often has a `.aux.xml`, `.ovr` or `.tfw`
#'   alongside carrying its attribute table, overviews or georeferencing --
#'   so this controls how much of that company comes along.
#'
#'   The default depends on where the files are coming from, because
#'   "everything" only means something when a container bounds it:
#'
#'   \tabular{lll}{
#'     **`alsoExtract`** \tab **from an `archive`** \tab **from a `url`** \cr
#'     `NULL` (default) \tab every file in the archive \tab as for `"similar"` \cr
#'     `"similar"` \tab files sharing `targetFile`'s name without its extension
#'       \tab same, discovered by listing the remote directory \cr
#'     `NA` or `"none"` \tab `targetFile` only \tab `targetFile` only \cr
#'     a character vector \tab those files only \tab those files only \cr
#'   }
#'
#'   An archive bounds what "all files" can mean, so `NULL` extracts all of it.
#'   A `url` has no such bound -- the server may hold thousands of unrelated
#'   files -- so `NULL` there means `targetFile` and its companions, never the
#'   whole remote directory.
#'
#'   Each element of a character vector may also be a regular expression: if an
#'   element does not match any archive member literally (by relative path or
#'   basename), it is passed to `grep()` against the archive's file list and all
#'   matching members are extracted. For example,
#'   `alsoExtract = "CMD_sm|CMD_sp"` extracts every file whose name contains
#'   `CMD_sm` or `CMD_sp`. See table in [preProcess()].
#'
#' @param destinationPath Character string of a directory in which to download
#'   and save the file that comes from `url` and is also where the function
#'   will look for `archive` or `targetFile`.
#'   To prevent repeated downloads in different locations, the user can also set
#'   `options("reproducible.destinationPathShared")` to one or more local file paths to
#'   search for the file before attempting to download. Default for that option is
#'   `NULL` meaning do not search locally. The previous name
#'   `options("reproducible.inputPaths")` is still accepted as a backwards-compatible
#'   alias.
#'
#' @param fun Optional. If specified, this will attempt to load whatever
#'   file was downloaded during `preProcess` via `dlFun`. This can be either a
#'   function (e.g., sf::st_read), character string (e.g., "base::load"),
#'   NA (for no loading, useful if `dlFun` already loaded the file) or
#'   if extra arguments are required
#'   in the function call, it must be a call naming
#'   `targetFile` (e.g., `sf::st_read(targetFile, quiet = TRUE)`)
#'   as the file path to the file to load. See details and examples below.
#'
#' @param quick Logical. This is passed internally to [Checksums()]
#'   (the quickCheck argument), and to
#'   [Cache()] (the quick argument). This results in faster, though
#'   less robust checking of inputs. See the respective functions.
#'
#' @param purge Logical or Integer. `0/FALSE` (default) keeps existing `CHECKSUMS.txt` file and
#'   `prepInputs` will write or append to it. `1/TRUE` will deleted the entire `CHECKSUMS.txt` file.
#'    Other options, see details.
#'
#' @param overwrite Logical. Only used for the `writeTo` file (see [postProcessTo()]): whether
#'   an existing `writeTo` file may be replaced. If not supplied, it is replaced, so re-running
#'   a call rewrites its own output; `overwrite = FALSE` stops instead. It has no effect on
#'   downloading: see the "Re-downloading" section.
#'
#' @param ... Additional arguments passed to
#'   [postProcess()] and [reproducible::Cache()].
#'  Since `...` is passed to [postProcess()], these will
#'  `...` will also be passed into the inner
#'  functions, e.g., [cropInputs()]. Possibly useful other arguments include
#'  `dlFun` which is passed to `preProcess`. See details and examples.
#'
#' @param useCache Passed to `Cache` in various places.
#'   Defaults to `getOption("reproducible.useCache", 2L)` in `prepInputs`, and
#'   `getOption("reproducible.useCache", FALSE)` if calling any of the inner
#'   functions manually. For `prepInputs`, this mean it will use `Cache`
#'   only up to 2 nested levels, which includes `preProcess`. `postProcess` and
#'   its nested `*Input` functions (e.g., `cropInputs`, `projectInputs`,
#'   `maskInputs`) are no longer internally cached, as `terra` processing speeds
#'   mean internal caching is more time consuming. We recommend caching the full
#'   `prepInputs` call instead (e.g. `prepInputs(...) |> Cache()`).
#'
#' @param .tempPath Optional temporary path for internal file intermediate steps.
#'   Will be cleared `on.exit` from this function.
#'
#' @inheritParams Cache
#' @author Eliot McIntire, Jean Marchal, and Tati Micheletti
#' @export
#' @return
#' This is an omnibus function that will return an R object that will have resulted from
#' the running of [preProcess()] and [postProcess()] or [postProcessTo()]. Thus,
#' if it is a GIS object, it may have been cropped, reprojected, "fixed", masked, and
#' written to disk.
#'
#' @importFrom data.table data.table
#' @importFrom digest digest
#' @importFrom methods is
#' @importFrom utils methods modifyList
#' @include checksums.R download.R postProcess.R
#' @rdname prepInputs
#' @seealso [postProcessTo()], [downloadFile()], [extractFromArchive()],
#'          [postProcess()]; [urlLog()] lists the URLs a cache has recorded.
#' @examples
#' if (requireNamespace("terra", quietly = TRUE) &&
#'   requireNamespace("withr", quietly = TRUE)) {
#'   library(reproducible)
#'   withr::local_dir(withr::local_tempdir())
#'   # Make a dummy study area map -- user would supply this normally
#'   coords <- structure(c(-122.9, -116.1, -99.2, -106, -122.9, 59.9, 65.7, 63.6, 54.8, 59.9),
#'     dim = c(5L, 2L)
#'   )
#'   studyArea <- terra::vect(coords, "polygons")
#'   terra::crs(studyArea) <- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"
#'   # Make dummy "large" map that must be cropped to the study area
#'   outerSA <- terra::buffer(studyArea, 50000)
#'   terra::crs(outerSA) <- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"
#'   tf <- normPath(file.path(tempdir2(), "prepInputs2.shp"))
#'   terra::writeVector(outerSA, tf)
#'
#'   # run prepInputs -- load file, postProcess it to the studyArea
#'
#'   studyArea2 <- prepInputs(
#'     targetFile = tf, to = studyArea,
#'     fun = "terra::vect",
#'     destinationPath = tempdir2()
#'   ) |>
#'     suppressWarnings() # not relevant warning here
#'
#'   # clean up
#'   unlink("CHECKSUMS.txt")
#'
#'   ##########################################
#'   # Remote file using `url`
#'   ##########################################
#'   if (identical(Sys.getenv("NOT_CRAN"), "true")) {
#'     data.table::setDTthreads(2)
#'     # download a zip file from internet, unzip all files, load as shapefile
#'     # Don't know all the files -- prepInputs will guess: if the downloaded file is an
#'     #   archive, extract all files, then if there is a .shp, load it with sf::st_read
#'     dPath <- file.path(tempdir2(), "ecozones")
#'     shpUrl <- paste0(
#'       "https://github.com/PredictiveEcology/reproducible/releases/download/v3.1.1/",
#'       "ecozone_shp.zip"
#'     )
#'
#'     # Wrapped in a try because this needs internet
#'     shpEcozone <- try(prepInputs(destinationPath = dPath, url = shpUrl))
#'
#'     ##########################################
#'     # Local archive -- the same file, shipped with the package
#'     ##########################################
#'     # The remaining examples use the copy in `inst/ex`, so they need no internet
#'     dPath <- file.path(tempdir2(), "ecozonesLocal")
#'     checkPath(dPath, create = TRUE)
#'     file.copy(system.file("ex/ecozone_shp.zip", package = "reproducible"), dPath)
#'
#'     shpEcozone <- prepInputs(destinationPath = dPath, archive = "ecozone_shp.zip")
#'
#'     # Robust to partial file deletions: the missing files are re-extracted
#'     unlink(dir(file.path(dPath, "Ecozones"), full.names = TRUE)[1:2])
#'     shpEcozone <- prepInputs(destinationPath = dPath, archive = "ecozone_shp.zip")
#'
#'     # Once this is done, can be more precise in operational code:
#'     #  specify targetFile, alsoExtract, and fun, wrap with Cache
#'     ecozoneFilename <- file.path(dPath, "Ecozones", "ecozones.shp")
#'     # Note, you don't need to "alsoExtract" the archive... if the archive is not there, but the
#'     #   targetFile is there, it will not re-extract the archive.
#'     ecozoneFiles <- c("ecozones.dbf", "ecozones.prj", "ecozones.shp", "ecozones.shx")
#'     shpEcozone <- prepInputs(
#'       targetFile = ecozoneFilename,
#'       archive = "ecozone_shp.zip",
#'       fun = "terra::vect",
#'       alsoExtract = ecozoneFiles,
#'       destinationPath = dPath
#'     )
#'
#'     # Add a study area to Crop and Mask to
#'     # Create a "study area"
#'     coords <- structure(c(-122.98, -116.1, -99.2, -106, -122.98, 59.9, 65.73, 63.58, 54.79, 59.9),
#'       dim = c(5L, 2L)
#'     )
#'     studyArea <- terra::vect(coords, "polygons")
#'     terra::crs(studyArea) <- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"
#'
#'     shpEcozoneSm <- Cache(prepInputs,
#'       archive = "ecozone_shp.zip",
#'       targetFile = reproducible::asPath(ecozoneFilename),
#'       alsoExtract = reproducible::asPath(ecozoneFiles),
#'       studyArea = studyArea,
#'       fun = "terra::vect",
#'       destinationPath = dPath,
#'       writeTo = "EcozoneFile.shp"
#'     ) # passed to determineFilename
#'
#'     terra::plot(shpEcozone[, 1])
#'     terra::plot(shpEcozoneSm[, 1], add = TRUE, col = "red")
#'   }
#'   withr::deferred_run()
#' }
#'
#' ## Using quoted dlFun and fun -- this is not intended to be run but used as a template
#' ## prepInputs(..., fun = customFun(x = targetFile), customFun = customFun)
#' ##   # or more complex
#' ##  test5 <- prepInputs(
#' ##   targetFile = targetFileLuxRDS,
#' ##   dlFun =
#' ##     getDataFn(name = "GADM", country = "LUX", level = 0) # preProcess keeps file from this!
#' ##   ,
#' ##   fun = {
#' ##     out <- readRDS(targetFile)
#' ##     sf::st_as_sf(out)}
#' ##  )
prepInputs <- function(targetFile = NULL, url = NULL, archive = NULL, alsoExtract = NULL,
                       destinationPath = getOption("reproducible.destinationPath", "."),
                       fun = NULL,
                       quick = getOption("reproducible.quick"),
                       overwrite = getOption("reproducible.overwrite", FALSE),
                       purge = FALSE,
                       useCache = getOption("reproducible.useCache", 2),
                       .tempPath,
                       verbose = getOption("reproducible.verbose", 1),
                       ...) {
  .callingEnv <- parent.frame()
  ## Fire the URL-log hook here so we catch every prepInputs access including
  ## the COG fast-path (which bypasses preProcess). preProcess's own hook is
  ## gated on missing(.tempPath) so it only fires for direct preProcess calls.
  .logUrlAccess("prepInputs", url = url,
                targetFile = targetFile,
                archive = archive,
                alsoExtract = alsoExtract,
                destinationPath = destinationPath)
  messagePreProcess("Running ", .messageFunctionFn("prepInputs"), verbose = verbose, verboseLevel = 0)
  .message$IndentUpdate()
  stStart <- Sys.time()
  if (missing(.tempPath)) {
    .tempPath <- tempdir2(rndstr(1, 6))
    on.exit(
      {
        unlink(.tempPath, recursive = TRUE)
      },
      add = TRUE
    )
  }
  funCaptured <- substitute(fun)
  ## When fun is a bare variable name (e.g. fun = myFun), substitute() captures
  ## the symbol rather than the value. Force the R promise directly: this resolves
  ## the symbol in the frame where the promise was created (the caller's frame),
  ## which works correctly even when prepInputs is invoked via Cache's call chain.
  if (is.name(funCaptured))
    funCaptured <- fun
  if (is.character(url) && length(url) == 0L) url <- NULL
  prepInputsAssertions(environment())

  # Apply the `reproducible.urlRemap` hook BEFORE the COG fast-path. This lets a
  # Google Drive URL (resolved to its filename via drive_get) be redirected to a
  # Range-capable mirror, so the COG path can do partial `/vsicurl/` reads of
  # just the `to`/`cropTo` window. With no remap set this is a no-op.
  url <- .remapUrlEarly(url, verbose = verbose, ...)

  runNormalPreProcess <- TRUE

  # COG fast-path: triggered when url is HTTP(S), a spatial subsetting arg is
  # present, and the remote file is confirmed as a Cloud Optimized GeoTiff.
  if (isTRUE(getOption("reproducible.useCOG", TRUE)) &&
      !is.null(url) && !isNULLorNA(url) &&
      grepl("^https?://", url) &&
      (!is.null(list(...)$to) || !is.null(list(...)$cropTo) || !is.null(list(...)$maskTo))) {
    x_cog <- prepInputsCOG(url = url, verbose = verbose, ...)
    if (!identical(x_cog, "NULL")) {
      x <- x_cog
      runNormalPreProcess <- FALSE
    }
  }

  rpiut <- getOption("reproducible.prepInputsUrlTiles")
  if (runNormalPreProcess &&
      !(isNULLorNA(rpiut) || rpiut %in% FALSE) && (
    !is.null(list(...)$to) || !is.null(list(...)$cropTo) || !is.null(list(...)$maskTo)
  )) {
    if (!is.null(url) && isGoogleDriveDirectory(rpiut)) {
      message("Using prepInputsWithTiles because `to` is supplied and \n",
              "options(reproducible.prepInputsUrlTiles) is set to a Google Drive folder")
      x <- prepInputsWithTiles(url = url, destinationPath = destinationPath, purge = purge,
                               ...)
      if (!identical(x, "NULL")) runNormalPreProcess <- FALSE
    }

  }

  if (runNormalPreProcess) {

    ##################################################################
    # preProcess
    ##################################################################
    out <- preProcess(
      targetFile = targetFile,
      url = url,
      archive = archive,
      alsoExtract = alsoExtract,
      destinationPath = destinationPath,
      fun = funCaptured,
      quick = quick,
      ## `overwrite` is not passed: it is only for the writeTo file below. preProcess()
      ## replaces a missing or damaged download by itself, and purge = 7 downloads again.
      purge = purge,
      useCache = useCache,
      .tempPath = .tempPath,
      verbose = verbose,
      .callingEnv = .callingEnv,
      ...
    )

    ##################################################################
    # Load object to R
    ##################################################################
    # preProcess() returns out$fun = NULL when auto-guessing failed (e.g.
    # ambiguous archive contents, .shp missing from alsoExtract). The
    # download/extract layer is happy with that, but prepInputs() is the
    # loader and a NULL fun would silently produce an un-loaded result —
    # surprising and almost always a user error. If the caller explicitly
    # opted out of loading (`fun = NA`), respect that; otherwise stop early
    # with a message that points at the fix.
    if (is.null(out$fun) && !isTRUE(is.na(funCaptured))) {
      stop(
        "prepInputs cannot determine which function to use to load the result. ",
        "The file extension is ambiguous and no `fun` / `targetFile` was supplied. ",
        "Either specify `targetFile` and/or `fun`, or pass `fun = NA` to skip loading.",
        call. = FALSE
      )
    }
    x <- process(out,
                 funCaptured = funCaptured,
                 useCache = useCache, verbose = verbose, .callingEnv = .callingEnv, ...
    )
  }

  ##################################################################
  # postProcess
  ##################################################################
  needPostProcess <- ...names() %in% c(
    "studyArea", "rasterToMatch", "targetCRS", "to", "cropTo",
    "maskTo", "projectTo", "fixErrorsIn", "useSAcrs", "writeTo"
  )
  if (any(needPostProcess)) {
    TopoErrors <- list() # eventually to update a Google ID #TODO
    ## `overwrite` is only for this write. The `writeTo` file is this call's own output, so
    ## unless the caller chose, keep postProcessTo()'s default of TRUE: the
    ## reproducible.overwrite default (FALSE) made any re-run of the same call (e.g., after a
    ## Cache miss) stop with "already exists and `overwrite = FALSE`".
    overwritePost <- if (missing(overwrite)) TRUE else overwrite
    x <- withCallingHandlers(
      postProcessTo(from = x, ..., destinationPath = destinationPath, overwrite = overwritePost),
      message = function(m) {
        hasTopoExcError <- grepl("TopologyException: Input geom 0 is invalid", m$message)
        if (any(hasTopoExcError)) {
          TopoErrors <<- append(TopoErrors, list(m$message))
        }
      }
    )
  }
  .message$IndentRevert()
  stFinal <- reportTime(stStart, mess = paste0(.messageFunctionFn("prepInputs"), " done; took "), minSeconds = 10)
  # if (getOption("reproducible.savePrepInputsState", FALSE))
  #   savePrepInputsState(url, archive, out, stFinal, sysCalls = sys.calls())
  return(x)
}

#' Extract files from archive
#'
#' Extract zip or tar archive files, possibly nested in other zip or tar archives.
#'
#' @param archive Character string giving the path of the archive
#' containing the `file` to be extracted. This path must exist or be `NULL`
#'
#' @param destinationPath Character string giving the path where `neededFiles` will be
#' extracted. Defaults to the archive directory.
#'
#' @param neededFiles Character string giving the name of the file(s) to be extracted.
#'
#' @param extractedArchives Used internally to track archives that have been extracted from.
#' @param filesExtracted Used internally to track files that have been extracted.
#' @param checkSums A checksums file, e.g., created by Checksums(..., write = TRUE)
#' @param needChecksums A numeric, with `0` indicating do not write a new checksums,
#'                      `1` write a new one,
#'                      `2` append new information to existing one.
#' @param checkSumFilePath The full path to the checksum.txt file
#' @param quick Passed to `Checksums`
#' @param ... Passed to `unzip` or `untar`, e.g., `overwrite`
#' @inheritParams prepInputs
#'
#' @return A character vector listing the paths of the extracted archives.
#'
#' @author Jean Marchal and Eliot McIntire
#'
extractFromArchive <- function(archive,
                               destinationPath = getOption("reproducible.destinationPath", dirname(archive)),
                               neededFiles = NULL, extractedArchives = NULL, checkSums = NULL,
                               needChecksums = 0, filesExtracted = character(),
                               checkSumFilePath = character(), quick = FALSE,
                               verbose = getOption("reproducible.verbose", 1),
                               .tempPath, ...) {
  if (!is.null(archive)) {
    if (!(any(c(knownArchiveExtensions) %in% fileExt(archive)))) {
      stop(
        "Archives of type ", fileExt(archive), " are not currently supported. ",
        "Try extracting manually then placing extracted files in ", destinationPath
      )
    }
  }
  if (!is.null(archive) && !is.null(neededFiles)) {
    neededFiles <- setdiff(neededFiles, archive)
  }
  # neededFiles <- setdiff(basename2(neededFiles), basename2(archive))
  if (length(neededFiles) == 0) neededFiles <- NULL
  result <- if (!is.null(neededFiles)) {
    checkSums[checkSums$expectedFile %in% makeRelative(neededFiles, destinationPath), ]$result
  } else {
    "NotOK"
  }
  extractedObjs <- list(filesExtracted = character())
  # needs to pass checkSums & have all neededFiles files
  neededFilesRel <- makeRelative(neededFiles, destinationPath)
  hasAllFiles <- if (NROW(checkSums)) {
    all(neededFilesRel %in% checkSums$expectedFile) # need basename2 for comparison with checkSums
  } else {
    FALSE
  }

  errs <- character()
  for (dontUse in dontUses) {
    tryC <- try({
      if (!(all(compareNA(result, "OK")) && hasAllFiles)) {
        if (!is.null(archive)) {
          if (!file.exists(archive[1])) {
            stop(
              "No archive exists with filename: ", archive[1],
              ". Please pass an archive name to a path that exists"
            )
          }
          args <- list(archive[1], exdir = destinationPath[1])
          funWArgs <- .whichExtractFn(archive[1], args, dontUse = dontUse)

          # need to deal with \\ vs. / and also needs to stay relative
          filesInArchive <- makeRelative(.listFilesInArchive(archive), destinationPath)
          if (is.null(neededFiles)) {
            neededFiles <- filesInArchive
          }

          neededFiles <- checkRelative(neededFiles, absolutePrefix = destinationPath, filesInArchive)
          neededFilesRel <- makeRelative(neededFiles, destinationPath) # neededFiles may have been changed
          neededFiles <- makeAbsolute(neededFiles, destinationPath)
          # need to re-Checksums because
          checkSums <- .checkSumsUpdate(
            destinationPath = destinationPath,
            newFilesToCheck = neededFiles,
            checkSums = checkSums,
            checkSumFilePath = checkSumFilePath
          )
          # Compute result AFTER the update so it reflects current disk state.
          # Previously computed before .checkSumsUpdate, so files just extracted
          # would show NROW(result) == 0, forcing a spurious re-extraction attempt.
          result <- if (NROW(checkSums)) {
            checkSums[checkSums$expectedFile %in% neededFilesRel, ]$result
          } else {
            logical(0)
          }

          # isOK will have "directories" so it will be longer than neededFiles
          isOK <- if (!is.null(checkSums)) {
            .compareChecksumsAndFilesAddDirs(checkSums, neededFiles, destinationPath)
          } else {
            FALSE
          }

          # recheck, now that we have the whole file list
          if (!(all(isOK)) || NROW(result) == 0) {
            # don't extract if we already have all files and they are fine

            # use binary addition -- 1 is new file, 2 is append
            if (needChecksums == 0) needChecksums <- 2
            filesInArchiveAbs <- makeAbsolute(filesInArchive, destinationPath)
            if (length(archive) > 1) {
              filesExtracted <- c(
                filesExtracted,
                .callArchiveExtractFn(funWArgs$fun, funWArgs$args,
                                      absolutePrefix = destinationPath, archive = archive,
                                      files = basename2(archive[2]), .tempPath = .tempPath
                )
              )
              # recursion, removing one archive
              extractedObjs <- extractFromArchive(
                archive[-1],
                destinationPath = destinationPath,
                neededFiles = neededFiles,
                extractedArchives = extractedArchives,
                checkSums = checkSums,
                quick = quick,
                needChecksums = needChecksums,
                checkSumFilePath = checkSumFilePath,
                filesExtracted = filesExtracted,
                verbose = verbose,
                .tempPath = .tempPath
              )
            } else if (any(neededFiles %in% filesInArchiveAbs) || is.null(neededFiles)) {
              possibleFolders <- dir.exists(filesInArchive)
              if (sum(possibleFolders)) {
                filesInArchive <- setdiff(filesInArchive, possibleFolders)
              }
              neededFilesRel <- if (is.null(neededFiles)) {
                NULL
              } else {
                if (!is.null(names(isOK))) {
                  names(isOK)[!isOK]
                } else {
                  makeRelative(neededFiles[!isOK], destinationPath)
                }
              }
              filesToExtractNow <- intersect(filesInArchive, neededFilesRel)
              dt <- data.table(files = filesToExtractNow)
              # extractingTheseFiles <- paste(filesToExtractNow, collapse = "\n")
              # extractingTheseFiles <- paste(basename2(filesInArchive[basename2(filesInArchive) %in%
              #                                                         neededFiles]), collapse = ", ")
              # if (!any(nzchar(filesToExtractNow)))
              #   extractingTheseFiles <- paste0("all files: ",
              #                                  paste(filesInArchive, collapse = "\n"))
              messagePreProcess("From:\n", archive[1], "  \n", "Extracting", verbose = verbose)
              messageDF(dt, indent = .message$PreProcessIndent, verbose = verbose, colour = getOption("reproducible.messageColourPrepInputs"))
              filesExtracted <- c(
                filesExtracted,
                .callArchiveExtractFn(funWArgs$fun,
                                      funWArgs$args,
                                      absolutePrefix = destinationPath,
                                      files = filesToExtractNow,
                                      archive = archive,
                                      .tempPath = .tempPath
                )
              )
            } else {
              # don't have a 2nd archive, and don't have our neededFiles file
              # isArchive <- grepl(fileExt(filesInArchive), pattern = "(zip|tar|rar)", ignore.case = TRUE)
              isArchive <- grepl(fileExt(filesInArchive),
                                 pattern = paste0("(", paste(knownArchiveExtensions, collapse = "|"), ")"), ignore.case = TRUE
              )

              if (any(isArchive)) {
                arch <- makeRelative(filesInArchive[isArchive], destinationPath)
                filesExtracted <- c(
                  filesExtracted,
                  .callArchiveExtractFn(funWArgs$fun, funWArgs$args,
                                        files = arch,
                                        absolutePrefix = destinationPath,
                                        archive = archive,
                                        .tempPath = .tempPath
                  )
                )
                filesExtracted <- unique(filesExtracted) # maybe unnecessary

                prevExtract <- lapply(makeAbsolute(arch, destinationPath), function(ap) {
                  extractFromArchive(
                    archive = ap, destinationPath = destinationPath,
                    neededFiles = neededFiles,
                    extractedArchives = extractedArchives,
                    filesExtracted = filesExtracted,
                    checkSums = checkSums,
                    needChecksums = needChecksums,
                    checkSumFilePath = checkSumFilePath,
                    quick = quick,
                    .tempPath = .tempPath
                  )
                })

                extractedArchives <- c(prevExtract[[1]]$extractedArchives, extractedArchives)
                filesExtracted <- unique(c(prevExtract[[1]]$filesExtracted, filesExtracted))
              }
            }
          } else {
            messagePreProcess("Skipping extractFromArchive: all files already present", verbose = verbose)
            filesExtracted <- checkSums[checkSums$expectedFile %in%
                                          makeRelative(filesInArchive, destinationPath), ]$expectedFile
            filesExtracted <- makeAbsolute(filesInArchive, destinationPath)
          }
        }
      } else {
        if (!is.null(archive)) { # if archive is null, it means there was no archive passed
          messagePreProcess("Skipping extractFromArchive: all needed ",
                            "files now present",
                            verbose = verbose
          )
        }
        filesExtracted <- setdiff(neededFiles, if (!is.null(archive)) makeRelative(archive, destinationPath))
      }
    })
    if (!is(tryC, "try-error")) {
      break
    }
    errs <- c(errs, conditionMessage(attr(tryC, "condition")))
    if (identical(dontUse, tail(dontUses, 1)[[1]])) {
      stop(.message$stopAllExtractAttempts(archive[1], errs), call. = FALSE)
    }
  }

  list(
    extractedArchives = c(extractedArchives, archive),
    neededFiles = neededFiles, # these may have been corrected for user supplying incorrect basename path
    filesExtracted = unique(c(filesExtracted, extractedObjs$filesExtracted)),
    needChecksums = needChecksums,
    checkSums = checkSums
  )
}

#' Try to pick a file to load
#'
#' @keywords internal
#' @rdname guessAtTarget
#' @name guessAtTarget
#' @importFrom utils unzip untar
#' @importFrom stats setNames
#' @inheritParams postProcess
#' @param filesExtracted A character vector of all files that have been extracted (e.g.,
#'                       from an archive)
#' @param destinationPath Full path of the directory where the target file should be
#' @param messageGuessing Logical. If `TRUE` (the default, used when a load will
#'   follow, e.g. from `prepInputs`), emit the messages about the guessed
#'   `targetFile`/`fun` (e.g. "targetFile was not specified", "Picking the last
#'   one"). A direct `preProcess()` call sets this to `FALSE` because it never
#'   loads the object, so those messages would be misleading; the guessing
#'   itself (and the returned values) is unchanged.
#' @keywords internal
.guessAtTargetAndFun <- function(targetFilePath,
                                 destinationPath = getOption("reproducible.destinationPath", "."),
                                 filesExtracted, fun = NULL, verbose = getOption("reproducible.verbose", 1),
                                 messageGuessing = TRUE) {
  # `messageGuessing = FALSE` keeps the target/fun guessing (the result still
  # needs a targetFile + fun) but suppresses the user-facing messages about it.
  # This is used by direct preProcess() calls, which never load the object, so
  # "targetFile was not specified", "Picking the last one", etc. are misleading.
  # fun = NA means "don't load anything" — skip all guessing and messaging.
  # Guard is.na() with is.atomic + length-1 so a user-supplied language object
  # (e.g. `fun = sf::st_read(targetFile)`) doesn't trip "is.na() applied to
  # non-(list or vector) of type 'language'".
  if (is.atomic(fun) && length(fun) == 1L && isTRUE(is.na(fun)))
    return(list(targetFilePath = targetFilePath, fun = fun))
  if (all(!is.na(targetFilePath))) {
    # Drop OS-injected archive metadata from auto-discovered candidates so they aren't
    # picked when no targetFile is specified. Covers macOS (__MACOSX/*, ._* AppleDouble,
    # .DS_Store) and Windows (Thumbs.db, desktop.ini). If the user explicitly named such
    # a file via targetFilePath, it is preserved via the union below.
    if (length(filesExtracted)) {
      bn <- basename(filesExtracted)
      isOSMeta <- grepl("(^|/)__MACOSX(/|$)", filesExtracted) |
        startsWith(bn, "._") |
        bn %in% c(".DS_Store", "Thumbs.db", "desktop.ini")
      filesExtracted <- filesExtracted[!isOSMeta]
    }
    possibleFiles <- unique(c(targetFilePath, filesExtracted))
    whichPossFile <- possibleFiles %in% targetFilePath
    if (isTRUE(any(whichPossFile))) {
      possibleFiles <- possibleFiles[whichPossFile]
    }
    isShapefile <- FALSE
    isRaster <- FALSE
    isRDS <- FALSE
    fileExt <- fileExt(possibleFiles)
    feKnown <- .fileExtsKnown() # An object in helpers.R

    funPoss <- lapply(fileExt, function(fe) feKnown[startsWith(prefix = feKnown[[1]], fe), ])
    funPoss <- do.call(rbind, funPoss)

    ## The sf web page only helps to guess `fun`, or to pick a file sf can read; with both
    ## supplied there is nothing to guess, so do not fetch it (it needs rvest and the network).
    nothingToGuess <- !is.null(fun) && length(targetFilePath) > 0
    if (NROW(funPoss) == 0 && length(possibleFiles) && !nothingToGuess) {
      funPoss <- checkSFWebPage(funPoss, fileExt, feKnown, verbose)
    }

    if (length(funPoss)) {
      isShapefile <- fileExt %in% funPoss[funPoss[, "type"] == vectorType(), "extension"]
      isRaster <- fileExt %in% funPoss[funPoss[, "type"] == rasterType(), "extension"]
      isRDS <- fileExt %in% funPoss[funPoss[, "extension"] == .rdsFormat, "extension"]
      if (any(isShapefile)) {
        if (is.null(fun)) {
          if (requireNamespace("sf", quietly = TRUE)) {
            if (!isTRUE(grepl("st_read", fun))) {
              messagePreProcess(
                "Using sf::st_read on shapefile because sf package is available; to read it ",
                "with terra instead, use fun = 'terra::vect' or ",
                "options('reproducible.shapefileRead' = 'terra::vect')"
              )
            }
          }
        }
      }
    }
    if (is.null(fun)) {
      fun <- unique(funPoss[, "fun"])
      if (length(fun) > 1) {
        if (sum(isRaster) > 0 && sum(isShapefile) > 0) {
          isRaster[isRaster] <- FALSE
          funPoss <- funPoss[funPoss$type == vectorType(), ]
          fun <- unique(funPoss[, "fun"])
          message("The archive has both a shapefile and a raster; selecting the shapefile. If this is incorrect, specify targetFile")
        } else {
          stop(
            "more than one file; can't guess at function to load with; ",
            "please supply 'fun' or 'targetFile' argument to reduce ambiguity"
          )
        }
      }
      # If we can't guess `fun`, leave it NULL. preProcess() does not load the
      # object, so this is fine when called directly. prepInputs()'s process()
      # already handles a NULL fun gracefully by returning targetFilePath.
      if (length(fun) == 0) fun <- NULL
    }
    if (is.null(targetFilePath) || length(targetFilePath) == 0) {
      secondPartOfMess <- if (any(isShapefile)) {
        c(
          " Trying ", fun, " on ", paste(possibleFiles[isShapefile], collapse = ", "), ".",
          " If that is not correct, please specify a different targetFile",
          " and/or fun."
        )
      } else if (is.null(fun)) {
        c(" Also, file extension does not unambiguously specify how it should be loaded. Please specify fun.")
      } else {
        c(
          " Trying ", fun, ".\n",
          " If that is not correct, please specify a targetFile",
          " and/or different fun. The current files in the destinationPath",
          " are: \n",
          paste(possibleFiles, collapse = "\n")
        )
      }
      if (messageGuessing)
        messagePreProcess(c("targetFile was not specified.", secondPartOfMess), verbose = verbose)

      targetFilePath <- if (is.null(fun)) {
        NULL
      } else if (length(possibleFiles[isShapefile]) > 0) {
        possibleFiles[isShapefile]
      } else {
        if (any(isRaster)) {
          possibleFiles[isRaster]
        } else if (any(isRDS)) {
          possibleFiles[isRDS]
        } else {
          messagePreProcess("Don't know which file to load. Please specify targetFile.", verbose = verbose)
        }
      }
      if (length(targetFilePath) > 1) {
        if (messageGuessing) {
          messagePreProcess("More than one possible files to load:\n", verbose = verbose)
          if (length(targetFilePath) > 100) {
            filesForMess <- data.table(Extracted = targetFilePath)
            messageDF(filesForMess, indent = .message$PreProcessIndent, verbose = verbose)
          } else {
            filesForMess <- paste(targetFilePath, collapse = "\n")
            messagePreProcess(filesForMess)
          }
          messagePreProcess("Picking the last one. If not correct, specify a targetFile.", verbose = verbose)
        }
        targetFilePath <- targetFilePath[length(targetFilePath)]
      }
    }
  }
  list(targetFilePath = targetFilePath, fun = fun)
}

#' @importFrom utils untar unzip
.whichExtractFn <- function(archive, args, dontUse = NULL) {
  out <- NULL
  if (!(is.null(archive))) {
    if (!is.na(archive)) {
      ext <- tolower(fileExt(archive))
      if (!ext %in% knownArchiveExtensions) {
        stop(
          "preProcess can only deal with archives with following extensions:\n",
          paste(knownArchiveExtensions, collapse = ", ")
        )
      }
      canUseArchive <- .requireNamespace("archive")
      mustUseArchive <- !(ext %in% knownInternalArchiveExtensions)
      useArchive <- (mustUseArchive && canUseArchive || canUseArchive)
      sevenZ <- ""
      unrar <- ""
      if (mustUseArchive && canUseArchive %in% FALSE) {
        sevenZ <- Sys.which("7z")
        unrar <- Sys.which("unrar")
        doStop <- TRUE
        if (ext %in% "rar") {
          if (nchar(sevenZ) || nzchar(unrar)) {
            mustUseArchive <- FALSE
            canUseArchive <- FALSE
            doStop <- FALSE
          }
        }

        if (isTRUE(doStop))
          stop(.message$stopNeedArchive(archive))
      }
      if (useArchive && .requireNamespace("archive") && !isTRUE(any(dontUse %in% "archive"))) {
        fun <- archive::archive_extract
      } else { # base R or system call functions
        if (ext == "zip" && !isTRUE(any(dontUse %in% "unzip"))) {
          fun <- unzip
          args <- c(args, list(junkpaths = FALSE))
        } else if (ext %in% c("tar", "tar.gz", "gz") && !isTRUE(any(dontUse %in% "untar"))) {
          fun <- untar
        } else { # system only
          if (ext == "rar" && !isTRUE(any(dontUse %in% "unrar")) && nzchar(unrar)) {
            fun <- "unrar"
          } else if (nzchar(sevenZ)) { # if (ext == "7z") {
            fun <- "7z"
          } else {
            stop(.message$stopNeedArchive(archive))
          }
        }
      }
      out <- list(fun = fun, args = args)
    }
  }
  return(out)
}

#' @keywords internal
#' @importFrom utils capture.output
.callArchiveExtractFn <- function(fun, args, files, overwrite = TRUE,
                                  absolutePrefix = getOption("reproducible.destinationPath", "."),
                                  archive = "",
                                  verbose = getOption("reproducible.verbose", 1), .tempPath) {
  argList <- list(files = files)
  argList$files <- makeRelative(argList$files, absolutePrefix)

  if (missing(.tempPath)) {
    .tempPath <- tempdir2(rndstr(1, 6))
    on.exit(
      {
        unlink(.tempPath, recursive = TRUE)
      },
      add = TRUE
    )
  }

  if (is.character(fun)) {
    if (!fun %in% knownSystemArchiveExtensions) {
      fun <- eval(fun)
    }
  }

  origExdir <- args$exdir
  if (!is.null(args$exdir)) {
    args$exdir <- .tempPath
  }

  if (is.character(fun)) {
    messagePreProcess(
      paste0("The archive cannot be opened using R tools. Trying a system call to ", fun),
      verbose = verbose)
    extractSystemCallPath <- .testForArchiveExtract(archive)
    if (grepl(x = extractSystemCallPath, pattern = "7z")) {
      prependPath <- if (isWindows()) {
        paste0("\"", extractSystemCallPath, "\"")
      } else {
        extractSystemCallPath
      }

      # This spits out a message on non-Windows about arguments that are ignored
      suppressMessages({
        output <- system(paste0(prependPath, " x -aoa -o\"", .tempPath, "\" \"",
                                args[[1]], "\""),
                         wait = TRUE,
                         ignore.stdout = FALSE,
                         ignore.stderr = FALSE,
                         invisible = TRUE,
                         show.output.on.console = FALSE, intern = TRUE
        )
      })
    } else {
      ## `unrar` here is a bare command name, unlike the 7z paths above which
      ## come from Sys.which(); without this guard a missing unrar silently
      ## returns status 127 and the extraction quietly does nothing.
      if (nzchar(Sys.which("unrar"))) {
        system(paste0("unrar x ", args[[1]], " ", .tempPath), wait = TRUE, ignore.stdout = TRUE)
      } else {
        messagePreProcess("`unrar` not found; cannot extract ", args[[1]], verbose = verbose)
      }
    }
    # list of full paths of all extracted files!
    # extractedFiles <- list.files(path = .tempPath, recursive = TRUE, include.dirs = TRUE)
    # internalFolders <- extractedFiles[fileExt(extractedFiles) == ""]
    # extractedFiles <- setdiff(x = extractedFiles, y = internalFolders)
  } else {
    # Try the direct, then indirect
    isUnzip <- if (identical(unzip, fun)) TRUE else ("overwrite" %in% names(formals(fun)))
    argList <- if (isUnzip) {
      c(argList, overwrite = overwrite)
    } else {
      c(argList)
    }

    # Start the extracting, starting with `archive`
    worked <- FALSE
    if (.requireNamespace("archive", stopOnFALSE = FALSE)) {
      #system.time(
        extractedFiles <- archive::archive_extract(args[[1]], args$exdir, argList$files)
      #  )
      listOfFilesExtracted <- extractedFiles <- list.files(
        path = .tempPath,
        # list of full paths of all extracted files!
        recursive = TRUE,
        all.files = TRUE,
        include.dirs = TRUE
      )

      worked <- all(extractedFiles %in% listOfFilesExtracted)
    }

    if (!worked) {
      if (exists("listOfFilesExtracted", inherits = FALSE))
        rm(listOfFilesExtracted)

      opt <- options("warn")$warn
      on.exit(options(warn = opt), add = TRUE)
      options(warn = 1)
      tooBig <- file.size(args[[1]]) > 5e9
      worked <- FALSE
      if (isUnzip && !tooBig) {
        fattrs <- unzip(args[[1]], list = TRUE)
        ids <- which(fattrs[["Name"]] %in% argList$files)
        tooBig <- any(fattrs[ids, ]["Length"][[1]] >= 4294967295) ## files >= 4GB are truncated; see ?unzip
      }

      if (!tooBig) {
        messagePreProcess("Extracting with R's unzip ... ")
        stExtract <- # system.time(
          mess <- capture.output(
          {
            extractedFiles <- do.call(fun, c(args, argList))
          },
          type = "message"
        )# )
        worked <- if (isUnzip) {
          all(normPath(file.path(args$exdir, argList[[1]])) %in% normPath(extractedFiles))
        } else {
          isTRUE(extractedFiles == 0)
        }
      }
      if (!isTRUE(worked) || isTRUE(tooBig)) {
        unz <- Sys.which("unzip")
        sZip <- Sys.which("7z")

        if (!isTRUE(tooBig)) {
          messagePreProcess("File unzipping using R does not appear to have worked.",
                            " Trying a system call of unzip...",
                            verbose = verbose
          )
        } else {
          messPart1 <- "R's unzip utility cannot handle a zip file this size.\n"
          if (nchar(sZip) > 0) {
            messagePreProcess(messPart1, verbose = verbose)
          } else {
            stop(
              paste(
                messPart1,
                # "Install 7zip and add it to your PATH (see https://www.7-zip.org/)."
                "Try installing the archive package then rerunning: \ninstall.packages('archive')"
              )
            )
          }
        }

        if (file.exists(args[[1]])) {
          pathToFile <- normPath(args[[1]])
        } else {
          if (file.exists(file.path(args$exdir, args[[1]]))) {
            pathToFile <- normPath(file.path(args$exdir, args[[1]]))
          } else {
            warning(mess)
            stop(
              "prepInputs cannot find the file ", basename2(args[[1]]), ".",
              " The file might have been moved during unzipping or is corrupted."
            )
          }
        }
        if (nchar(sZip) > 0) {
          messagePreProcess("Using '7zip'")
          op <- setwd(.tempPath)
          on.exit(
            {
              setwd(op)
            },
            add = TRUE
          )
          lstFiles <- system(paste0(sZip, " l ", pathToFile), intern = TRUE, wait = TRUE)
          startAndEnd <- grep("-----------", lstFiles)
          if (diff(startAndEnd) > 1) {
            lstFiles <- lstFiles[(startAndEnd[1] + 1):(startAndEnd[2] - 1)]
          }
          needListFiles <- FALSE
          if (length(files)) {
            filesAreInArch <- filenamesFromArchiveLst(lstFiles)
            if (all(files %in% filesAreInArch)) {
              if (all(filesAreInArch %in% files))
                needListFiles <- FALSE
              else
                needListFiles <- TRUE
            } else {
              stop("Some files are not in the archive (", pathToFile, "). Specifically:\n",
                   paste(files[!files %in% filesAreInArch], collapse = "\n"))
            }
          }

          # filesAreInArch <- unlist(lapply(files, function(x) any(grepl(x, lstFiles))))
          arg22 <- paste0(" x ", pathToFile)
          if (needListFiles) {
            arg22 <- paste(arg22, paste(files, collapse = " "))
          }
          system2(sZip,
                  args = arg22,
                  wait = TRUE,
                  stdout = NULL
          )
        } else if (nchar(unz) > 0) {
          messagePreProcess("Using 'unzip'")
          system2(unz,
                  args = paste0(pathToFile, " -d ", .tempPath),
                  wait = TRUE,
                  stdout = NULL
          )
        } else {
          if (nchar(unz) == 0) {
            stop(
              "unzip command cannot be found.",
              " Please try reinstalling Rtools if on Windows, and/or add unzip to system path",
              " (e.g., see 'https://cran.r-project.org/bin/windows/Rtools/'.)"
            )
          }
          stop(
            "There was no way to unzip all files; try manually. The file is located at: \n",
            pathToFile
          )
        }
      }
    }
    if (!isUnzip) {
      extractedFiles <- files
    }
  }

  if (!exists("listOfFilesExtracted", inherits = FALSE))
    listOfFilesExtracted <- list.files(
      path = .tempPath,
      # list of full paths of all extracted files!
      all.files = TRUE,
      recursive = TRUE,
      include.dirs = TRUE
    )

  mess <- paste0("       ... Done extracting ", length(listOfFilesExtracted), " files")
  if (exists("stExtract", inherits = FALSE))
    mess <- paste0(mess, "; took ", format(as.difftime(stExtract[3], units = "secs"), units = "auto"))
  messagePreProcess(mess)

  from <- makeAbsolute(listOfFilesExtracted, .tempPath)
  on.exit(
    {
      if (any(file.exists(from))) {
        suppressWarnings(try(unlink(from), silent = TRUE))
      }
    },
    add = TRUE
  )

  args$exdir <- origExdir
  to <- file.path(args$exdir, listOfFilesExtracted)

  suppressWarnings({
    out <- hardLinkOrCopy(from, to, verbose = 0)
  })

  if (!isTRUE(all(file.exists(to)))) {
    stop(paste("Could not move listOfFilesExtracted from", .tempPath, "to", args$exdir))
  }
  listOfFilesExtracted <- to
  # unlink(.tempPath, recursive = TRUE) # don't delete it if it was not created here --> on.exit does this

  if (length(listOfFilesExtracted) == 0) {
    stop(
      "preProcess could not extract the files from the archive ", args[[1]], ".\n",
      "Please try to extract it manually to the destinationPath"
    )
  }
  return(listOfFilesExtracted)
}

#' @keywords internal

.isArchive <- function(filename) {
  if (!is.null(filename)) {
    filename <- if (length(filename)) {
      isArchive <- fileExt(filename) %in% knownArchiveExtensions
      if (any(isArchive)) {
        filename[isArchive]
      } else {
        NULL
      }
    } else {
      NULL
    }
  }
  return(filename)
}

#' @keywords internal
#' @importFrom utils capture.output
#' @importFrom data.table rbindlist as.data.table setDT setDF
appendChecksumsTable <- function(checkSumFilePath, filesToChecksum,
                                 destinationPath = getOption("reproducible.destinationPath", "."),
                                 append = TRUE, verbose = getOption("reproducible.verbose", 1),
                                 archive = NULL) {
  csf <- tempfile(fileext = ".TXT")
  areAbs <- isAbsolutePath(filesToChecksum)
  if (any(!areAbs)) {
    filesToChecksum[!areAbs] <- file.path(destinationPath, filesToChecksum[!areAbs])
  }
  capture.output(type = "message", {
    currentFiles <- Checksums(
      path = destinationPath, write = TRUE,
      files = filesToChecksum,
      checksumFile = csf,
      verbose = verbose
    )
  })

  ## The shared stash is scoped per archive by .sharedDirsFor(), and runChecksums()
  ## reads back from that scoped directory. Writing to the unscoped root instead put the
  ## rows somewhere the read side never looks, so an archive-derived file was never found
  ## in the stash: preProcess re-downloaded, then hit the "already exists at <stash>"
  ## branch in downloadRemote() -- an error under the default overwrite = FALSE, and a
  ## private re-extraction that replaced the stash under overwrite = TRUE. Either way the
  ## hardlink count never climbed past 2, so every study area kept its own copy.
  rip <- .sharedDirsFor(.getDestinationPathShared(), archive)
  checkSumFilePaths <- if (!is.null(rip)) {
    unique(c(checkSumFilePath, file.path(rip, basename(checkSumFilePath))))
  } else {
    checkSumFilePath
  }

  for (checkSumFilePath in checkSumFilePaths) {
    appendChecksumsTableWithCS(append, checkSumFilePath, destinationPath, filesToChecksum,
                               currentFiles = currentFiles, verbose = verbose)
  }
  return(currentFiles)
}


#' List files in either a `.zip` or or `.tar` file
#'
#' Makes the outputs from`.tar``.zip` the same, which they aren't by default.
#'
#' @param archive A character string of a single file name to list files in.
#' @param dontUse A character string or vector of unzipping tool(s) to not use,
#'   e.g., one or more of: `c("archive", "unzip", "7z")`
#'
#' @return A character string of all files in the archive.
#'
#' @keywords internal
#' @rdname listFilesInArchive
.listFilesInArchive <- function(archive, dontUse = NULL) {
  needSystemCall <- (length(archive) > 0 && fileExt(archive[1]) %in% knownSystemArchiveExtensions)

  errs <- character()
  for (dontUse in dontUses) {
    tryC <- try({

      if (length(archive) > 0) {
        if (file.exists(archive[1])) {
          fsArch <- file.size(archive[1])
          if (fsArch <= 10) {
            # corrupted
            unlink(archive[1])
            shared <- setdiff(.sharedCopiesOf(archive[1], archive[1]), normPath(archive[1]))
            message("archive (", archive[1], ") appears corrupted; deleting it.",
                    if (length(shared))
                      paste0(" Its copy in reproducible.destinationPathShared (",
                             paste(shared, collapse = ", "), ") may be corrupted too."),
                    " Rerun with purge = 7 to download it again.")
            return(NULL)
          }
          needSystemCall <- needSystemCall || fsArch > 2e9
        }
      }

      if (needSystemCall) {
        # `archive` may be several *guessed* candidates (.checkForSimilar() tries
        # <name>.rar/.tar/.zip when a download has no archive extension). Nothing
        # can be listed from one that is not on disk, and looking for 7-Zip/unrar
        # on its behalf can stop() on a machine without them -- so return before
        # probing, and probe for the first candidate only: passing the whole
        # vector made the probe's `if` a length-3 condition.
        if (!isTRUE(file.exists(archive[1]))) return(NULL)
        extractSystemCallPath <- .testForArchiveExtract(archive[1])
        funWArgs <- list(fun = extractSystemCallPath)
      } else {
        funWArgs <- .whichExtractFn(archive[1], NULL, dontUse = dontUse)
      }

      filesInArchive <- NULL
      if (!is.null(funWArgs$fun)) {
        if (file.exists(archive[1])) {
          if (!needSystemCall) {
            if (.requireNamespace("archive") && identical(archive::archive_extract, funWArgs$fun)) {
              filesInArchive <- archive::archive(archive[1])
            } else {
              filesInArchive <- funWArgs$fun(archive[1], list = TRUE)
            }
            nams <- names(filesInArchive)
            if ("Name" %in% nams) {
              # for zips, rm directories (length = 0)
              filesInArchive <- filesInArchive[filesInArchive$Length != 0, ]$Name
            } else if ("path" %in% nams) {
              # from archive::archive
              # Some zip files (e.g. Deflate64) cause archive::archive() to
              # report size = 0 for every entry even though the archive is valid
              # and non-empty.  Detect this and keep all paths rather than
              # incorrectly filtering everything out.
              allZeroSize <- all(filesInArchive$size == 0L) && file.size(archive[1]) > 0
              filesInArchive <- if (allZeroSize) {
                filesInArchive$path
              } else {
                filesInArchive[filesInArchive$size != 0, ]$path
              }
            } else {
              # untar & archive::archive
              filesInArchive
            }
          } else {
            if (grepl(x = extractSystemCallPath, pattern = "7z")) {
              extractSystemCall <- paste0("\"", extractSystemCallPath, "\"", " l \"", path.expand(archive[1]), "\"")
              if (isWindows()) {
                filesOutput <- captureWarningsToAttr(
                  system(extractSystemCall, show.output.on.console = FALSE, intern = TRUE)
                )
                warn <- attr(filesOutput, "warning")
                attr(filesOutput, "warning") <- NULL
              } else {
                # On Linux/MacOS
                filesOutput <- captureWarningsToAttr(
                  system(extractSystemCall, intern = TRUE, ignore.stderr = TRUE)
                )
                warn <- attr(filesOutput, "warning")
                attr(filesOutput, "warning") <- NULL
              }
            } else {
              archiveExtractBinary <- .archiveExtractBinary()
              if (is.null(archiveExtractBinary)) {
                stop("unrar is not on this system; please install it")
              }
              filesOutput <- system(paste0("unrar l ", archive[1]), intern = TRUE)
            }
            if (exists("warn", inherits = FALSE) && isTRUE(any(grepl("had status 2", warn)))) {
              stop(warn)
            }
            if (isTRUE(any(grepl("(Can not open the file as archive)|(Errors: 1)", filesOutput)))) {
              stop("archive appears defective")
            }
            # filesInBetween <- grep(pattern = "----", filesOutput)
            # filesLines <- filesOutput[(min(filesInBetween) + 1):(max(filesInBetween) - 1)]
            filesInArchive <- filenamesFromArchiveLst(filesOutput)
            # filenamesFromArchiveLst <- function(filesLines) {
            #   filesInArchive <- unlist(lapply(X = seq_along(filesLines), FUN = function(line) {
            #     first5trimmed <- unlist(strsplit(filesLines[[line]], split = " +"))[-(1:5)]
            #     if (length(first5trimmed) > 1)
            #       first5trimmed <- paste(first5trimmed, collapse = " ")
            #     # first5trimmed <- unlist(strsplit(filesLines[[line]], split = "  "))
            #     return(first5trimmed)
            #   }))
            # }
            if (length(filesInArchive) == 0) {
              stop("preProcess could not find any files in the archive ", archive)
            }
          }
        }
      }
      if (isTRUE(any(grepl("\\\\", filesInArchive))))
        filesInArchive <- gsub("\\\\", "/", filesInArchive)
    })
    if (!is(tryC, "try-error")) {
      break
    }
    errs <- c(errs, conditionMessage(attr(tryC, "condition")))
    if (identical(dontUse, tail(dontUses, 1)[[1]])) {
      stop(.message$stopAllExtractAttempts(archive[1], errs), call. = FALSE)
    }
  }
  return(filesInArchive)
}

.compareChecksumsAndFilesAddDirs <- function(checkSums, files, destinationPath) {
  isOK <- NULL
  if (!is.null(files)) {
    checkSumsDT <- data.table(checkSums)
    if (NCOL(checkSumsDT) == 0) {
      checkSumsDT <- Copy(.emptyChecksumsResult)
    }
    dirs <- makeRelative(dirname(files), destinationPath) # basename2(unique(dirname(files)))
    dirs <- dirs[nzchar(dirs)]
    filesDT <- data.table(files = unique(makeRelative(c(files, dirs), destinationPath)))
    isOKDT <- checkSumsDT[filesDT, on = c(expectedFile = "files")]
    isOKDT2 <- checkSumsDT[filesDT, on = c(actualFile = "files"), nomatch = NA]
    # fill in any OKs from "actualFile" into the isOKDT
    isOKDT[compareNA(isOKDT2$result, "OK"), "result"] <- "OK"
    if (!all(compareNA(isOKDT$result, "OK"))) {
      isOKDT <- checksumsDirsOk(isOKDT)
    }

    isOK <- compareNA(isOKDT$result, "OK")
    names(isOK) <- makeRelative(filesDT$files, destinationPath)
  }
  isOK
}

#' Tests if unrar or 7zip exist
#'
#' @return
#' unrar or 7zip path if exist, or NULL
#'
#' @author Tati Micheletti
#'
#' @keywords internal
#' @rdname archiveExtractBinary
#' @name archiveExtractBinary
.archiveExtractBinary <- function(verbose = getOption("reproducible.verbose", 1)) {
  possPrograms <- unique(unlist(lapply(c("7z", "unrar"), Sys.which)))
  extractSystemCallPath <- if (!all(possPrograms == "")) {
    possPrograms[nzchar(possPrograms)][1] # take first one if there are more than one
  } else {
    ""
  }
  ## Ask 7z itself whether it supports .rar -- `7z i` lists the compiled-in
  ## codecs and formats -- instead of querying a package manager.
  ##
  ## This previously ran `apt -qq list p7zip-rar`, which was wrong three ways:
  ## it answered a proxy question (is a Debian package installed) rather than
  ## the real one; its advice is meaningless off Debian/Ubuntu; and
  ## system(intern = TRUE) *errors* when the command does not exist, so it blew
  ## up wherever `apt` is absent. Gating it by OS did not help -- "Linux" is not
  ## "has apt" (Fedora, RHEL, Arch, SUSE) -- and that is exactly how 3.2.0
  ## reached CRAN with a test ERROR on r-devel-linux-x86_64-fedora-{clang,gcc}.
  ## `extractSystemCallPath` came from Sys.which(), so this call cannot hit that
  ## failure mode.
  if (grepl("7z", extractSystemCallPath)) {
    sevenZipInfo <- tryCatch(
      system(paste0("\"", extractSystemCallPath, "\" i"),
             intern = TRUE, ignore.stderr = TRUE),
      error = function(e) character(0),
      warning = function(w) character(0)
    )
    ## only advise when 7z answered AND reported no Rar codec; an empty result
    ## means we could not tell, which is not grounds for a message
    if (length(sevenZipInfo) && !any(grepl("Rar", sevenZipInfo))) {
      messagePreProcess(.message$sevenZipNoRar(), verbose = verbose)
    }
  }

  if (identical(extractSystemCallPath, "")) {
    if (isWindows()) {
      extractSystemCallPath <- Sys.which("7z.exe")
      if (extractSystemCallPath == "") {
        messagePreProcess("prepInputs is looking for 'unrar' or '7z' in your system...", verbose = verbose)
        extractSystemCallPath <- list.files("C:/Program Files",
                                            pattern = "unrar.exe|7z.exe",
                                            recursive = TRUE,
                                            all.files = TRUE,
                                            full.names = TRUE
        )
        ## length(), THEN the value: list.files() can return several matches
        ## (a real Windows runner has both 7z.exe and unrar.exe under Program
        ## Files), and `x == ""` on a length-2 vector makes `||` error with
        ## "'length = 2' in coercion to 'logical(1)'" on R >= 4.3.
        if (length(extractSystemCallPath) == 0 || !nzchar(extractSystemCallPath[1])) {
          extractSystemCallPath <- list.files(dirname(Sys.getenv("SystemRoot")),
                                              pattern = "unrar.exe|7z.exe",
                                              recursive = TRUE,
                                              all.files = TRUE,
                                              full.names = TRUE
          )
          if (length(extractSystemCallPath) == 0 || !nzchar(extractSystemCallPath[1])) {
            extractSystemCallPath <- NULL
            messagePreProcess(.message$missingUnrar(withInstall = FALSE), verbose = verbose)
          } else {
            messagePreProcess("The extracting software was found in an unusual location: ",
                              extractSystemCallPath, ".",
                              "If you receive an error when extracting the archive, please install ",
                              "'7zip' or 'unrar' in 'Program Files' directory.",
                              verbose = verbose
            )
          }
        }
        extractSystemCallPath <- extractSystemCallPath[1]
      }
    } else {
      messagePreProcess(.message$missingUnrar(), verbose = verbose)
    }
  }
  if (!exists("extractSystemCallPath", inherits = FALSE)) extractSystemCallPath <- NULL
  if (is.null(extractSystemCallPath) || !nzchar(extractSystemCallPath)) extractSystemCallPath <- NULL

  return(extractSystemCallPath)
}

#' Returns `unrar` path and creates a shortcut as `.systemArchivePath`.
#' Was not incorporated in previous function so it can be used in the tests.
#'
#' @return
#' path to `unrar` or `7-zip` if it exists, and assign it to `.systemArchivePath`.
#' Advise the user if not found..
#'
#' @author Tati Micheletti
#'
#' @keywords internal
#' @rdname testForArchiveExtract
#' @name testForArchiveExtract
.testForArchiveExtract <- function(archive = "") {
  sevenzName <- grep("7z", knownSystemArchiveExtensions, value = TRUE)

  extractSystemCallPath <- NULL
  if (isTRUE(tools::file_ext(archive[1]) == sevenzName)) {
    extractSystemCallPath <- Sys.which(sevenzName)
  }

  if (is.null(extractSystemCallPath)) {
    if (!is.null(.systemArchivePath)) {
      extractSystemCallPath <- .systemArchivePath
    } else {
      # Find the path to unrar and assign to a package-stored object
      usrTg <- paste(sample(x = LETTERS, size = 15), collapse = "")
      # Cache for project-level persistence
      extractSystemCallPath <- Cache(.archiveExtractBinary, userTags = usrTg)
      utils::assignInMyNamespace(".systemArchivePath", extractSystemCallPath) # assign in namespace for pkg
    }
    if (is.null(extractSystemCallPath)) {
      clearCache(userTags = usrTg, ask = FALSE)
      stop(
        "prepInputs did not find '7-Zip' nor 'unrar' installed.",
        " Please install it before running prepInputs for a '.rar' archive"
      )
    }
  }
  return(extractSystemCallPath)
}

#' The known path for unrar or 7z
#' @rdname unrarPath
#' @name unrarPath
.systemArchivePath <- NULL

proj6Warn <- "NOT UPDATED FOR PROJ"

sevenzName <- "7z"
knownArchivePkgExtensions <- c("zip", "tar", "tar.gz", "gz", "rar", sevenzName, "cab")
knownInternalArchiveExtensions <- c("zip", "tar", "tar.gz", "gz")
# knownSystemArchiveExtensions <- c("rar", sevenzName, "unrar")
knownSystemArchiveExtensions <- c("rar", sevenzName)
knownArchiveExtensions <- unique(c(knownInternalArchiveExtensions, knownSystemArchiveExtensions,
                            knownArchivePkgExtensions))


prepInputsAssertions <- function(env) {
  noisy <- nullOr(c("character", "logical"), c("alsoExtract"), env = env)
  noisy <- nullOr(c("character", "logical"), c("useCache", "archive"), env)
  noisy <- nullOr(c("numeric", "logical"), c("purge", "verbose"), env)
  noisy <- nullOr("character", c(
    "destinationPath", "targetFile", "url", # "archive",
    ".tempPath"
  ), env = env)
  noisy <- nullOr("logical", c("quick", "overwrite"), env = env)
}

nullOr <- function(clses, vals, env) {
  vapply(vals, function(val) {
    out <- is.null(env[[val]])
    if (out) { # pull out fast if NULL
      return(out)
    }
    out <- inherits(env[[val]], clses)
    if (isFALSE(out)) {
      stop(
        val, " must be of class", "(es)"[(length(clses) > 1)], " ",
        paste(clses, collapse = ", "),
        " or set to its default. It is currently ", class(env[[val]]), "."
      )
    }
    out
  }, logical(1))
}

is.nulls <- function(x) lapply(x, is.null)



#' @include messages.R
process <- function(out, funCaptured,
                    useCache = getOption("reproducible.useCache"),
                    verbose = getOption("reproducible.verbose"),
                    .callingEnv = parent.frame(),
                    ...) {
  theFun <- out$fun
  suppressWarnings({
    naFun <- all(is.na(theFun))
  })

  funChar <- if (is.character(out$funChar)) out$funChar else NULL
  ## fun = f, with f holding a function, arrives here as the function itself; the text
  ## checks below (grepl) are for a character or call `fun`, so skip them for a function
  if (is.function(funCaptured)) funCaptured <- NULL

  out <- modifyList(out, list(...))

  argsFromPrepInputsFamily <- unique(c(
    .namesPostProcessFormals(), formalArgs(prepInputs), formalArgs(preProcess),
    "checkSums", "dots", "object"
  ))
  args <- NULL
  # keep the ones for theFun
  isAlreadyQuoted <- tryCatch(any(grepl("quote", theFun)), silent = TRUE,
                              error = function(e) FALSE)
  if (isAlreadyQuoted) {
    theFun <- eval(theFun, envir = out)
  }
  if (is.name(theFun))
    theFun <- eval(theFun, envir = .callingEnv)

  # need to differentiate sf::st_read from sf::st_read(targetFile, TRUE) -- both are calls, both length 3; both have pkgColon
  if (length(theFun) == 3 && isDollarSqBrPkgColon(theFun) && all(lengths(as.list(theFun)) == 1)) {
    theFun <- eval(theFun, envir = out)
  }
  if (naFun %in% FALSE && !is.call(theFun)) {
    formsForTheFun <- names(formals3(theFun))
    argsFromPrepInputsFamily <- setdiff(argsFromPrepInputsFamily, names(formals3(theFun)))
    argsPassingToTheFun <- out[!names(out) %in% argsFromPrepInputsFamily]
    args <- argsPassingToTheFun[names(argsPassingToTheFun) %in% formsForTheFun]
  }

  otherFiles <- out$checkSums[result == "OK"]
  .cacheExtra <- NULL
  if (NROW(otherFiles)) {
    .cacheExtra <- .robustDigest(sort(otherFiles$checksum.x))
  }
  out[["targetFile"]] <- out[["targetFilePath"]] # handle both

  if (!(naFun || is.null(theFun))) {

    x <- if (is.null(out$object)) {
      st <- Sys.time()
      messagePreProcess("Running `process` (i.e., loading file into R)", verbose = verbose, verboseLevel = 0)
      .message$IndentUpdate()
      if (!is.null(out$targetFilePath)) {
        if (!all(is.na(out$targetFilePath)))
          messagePreProcess("targetFile located at:\n", paste(out$targetFilePath, collapse = "\n"), verbose = verbose)
      }

      if (!isTRUE(is.na(out$targetFilePath)))
        messagePreProcess("Loading object into R", verbose = verbose)
      needRaster <- any(grepl("raster$|stack$|brick$", funCaptured)) ||
        any(grepl("raster$|stack$|brick$", funChar)) || any(grepl("raster", capture.output(show(theFun))))
      needTerra <- any(grepl("terra|rast$", funCaptured)) || any(grepl("terra|rast$", funChar)) ||
        any(grepl("terra", capture.output(show(theFun))))
      if (needRaster) {
        .requireNamespace("raster", stopOnFALSE = TRUE)
      }
      if ((needRaster || needTerra) && !is.call(theFun)) {
        ## Don't cache the reading of a raster
        ## -- normal reading of raster on disk is fast b/c only reads metadata
        outProcess <- try(do.call(theFun, append(list(asPath(out$targetFilePath)), args)))
        if (is(outProcess, "try-error")) {
          stop("Failed to read ", out$targetFilePath, " with the supplied function: ",
               attr(outProcess, "condition")$message)
        }
      } else {
        if (identical(theFun, base::load)) {
          if (is.null(args$envir)) {
            messagePreProcess("Running base::load, returning objects as a list. Pass envir = anEnvir ",
                              "if you would like it loaded to a specific environment",
                              verbose = verbose
            )
            tmpEnv <- new.env(parent = emptyenv())
            returnAsList <- TRUE
          } else {
            tmpEnv <- args$envir
            args$envir <- NULL
            returnAsList <- FALSE
          }
          args2 <- append(list(file = out$targetFilePath, envir = tmpEnv), args)
          outProcess <- do.call(theFun, args2)
          if (returnAsList) {
            outProcess <- as.list(tmpEnv, all.names = TRUE)
          }
        } else {
          useCache2 <- useCache
          if (any(fileExt(out$targetFilePath) %in% c(.qsFormat, .qs2Format, .rdsFormat)) &&
              !isTRUE(getOption("reproducible.useMemoise"))) {
            useCache2 <- FALSE
            messagePreProcess("targetFile is already a binary; skipping Cache while loading")
          }

          withCallingHandlers(
            # theFun could have been a call to get the function, e.g., fun = getOption("reproducible.shapefileRead")
            # so need to try 2x, just to figure out the function
            for (i in 1:2) {
              if (is.call(theFun)) { # an actual call, not just captured function name
                # put `targetFilePath` in the first position -- allows quoted call to use first arg
                out <- append(
                  append(
                    list(targetFilePath = out[["targetFilePath"]]),
                    out[-which(names(out) == "targetFilePath")]
                  ),
                  args
                )
                # out[["targetFile"]] <- out[["targetFilePath"]] # handle both
                if (is.null(funChar)) funChar <- paste0(substr(paste(format(theFun), collapse = " "), start = 1, stop = 40), "...")
                # key on what the call uses: the rest of `out` holds every CHECKSUMS.txt row in
                #  destinationPath, so any new file there would miss
                outUsed <- out[intersect(names(out), all.vars(theFun))]
                # objects the call takes from the caller are inputs too
                fromCaller <- setdiff(all.vars(theFun), names(out))
                fromCaller <- fromCaller[vapply(fromCaller, exists, logical(1), envir = .callingEnv)]
                outUsed <- append(outUsed, mget(fromCaller, envir = .callingEnv, inherits = TRUE))
                # each target file by its checksum; one without (local, or verified by a remote
                #  .hash file) is hashed, as the function-name form below does
                summed <- otherFiles$expectedFile[!is.na(otherFiles$checksum.x)]
                noSum <- out$targetFilePath[!makeRelative(out$targetFilePath, out$destinationPath) %in% summed]
                callExtra <- if (length(noSum)) list(.cacheExtra, asPath(noSum)) else .cacheExtra
                outProcess <- Cache(eval(theFun, envir = outUsed, enclos = .callingEnv),
                                    useCache = useCache2, .cacheExtra = callExtra,
                                    .functionName = funChar, omitArgs = "enclos"
                )
              } else {
                args2 <- append(list(asPath(out$targetFilePath)), args)
                outProcess <- Cache(do.call, theFun, args2,
                                    useCache = useCache2, .cacheExtra = .cacheExtra,
                                    .functionName = funChar
                )
              }
              # theFun could have been a call to get the function, e.g., fun = getOption("reproducible.shapefileRead")
              #  If this was the case, then the above will have just evaluated that
              if (identical(1L, length(outProcess))) {
                if (isTRUE(is.character(outProcess))) {
                  possTheFun <- eval(parse(text = outProcess), envir = out, enclos = .callingEnv)
                  if (isTRUE(is.function(possTheFun))) {
                    theFun <- possTheFun
                    next
                  }
                }
              }
              break
            },
            message = function(m) {
              m$message <- grep(paste0(.message$NoCachePathSupplied, "|useCache is FALSE"), m$message, invert = TRUE, value = TRUE)
              if (length(m$message)) {
                mm <- gsub("(.*)\n$", "\\1", m$message)
                message(mm) # this MUST NOT CREATE INDENTING -- using 'message' here
              }
              tryInvokeRestart("muffleMessage")
            }
          )
          # outProcess
        }
      }
      .message$IndentRevert()
      stNext <- reportTime(st, mess = "`process` done; took ", minSeconds = 10)
      outProcess

    } else {
      if (is.null(theFun) || !is.call(theFun) || naFun) {
        x <- out$object
      } else {
        # x <- out$object
        env1 <- new.env()
        list2env(out, envir = env1)
        eval(theFun, envir = env1)
      }
    }
  } else {
    x <- if ((is.null(theFun) || is.na(theFun)) && !is.null(out$object)) {
      out$object
    } else {
      messagePreProcess("No loading of object into R; fun = ", theFun, "; returning the targetFilePath: ",
                        out$targetFilePath, verbose = verbose)
      out$targetFilePath
    }
  }
  x
}

removeDirs <- function(paths) {
  out <- strsplit(paths, "\\\\|/")
  lens <- lengths(out)
  la <- unlist(lapply(unique(lens), function(len) {
    table(sapply(out[lens >= len], function(xx) paste(xx[seq(len)], collapse = "/")))
  }))
  dirs <- names(la[la > 1])
  paths <- paths[!paths %in% dirs]

}


filenamesFromArchiveLst <- function(filesOutput) {
  filesInBetween <- grep(pattern = "----", filesOutput)
  filesLines <- if (length(filesInBetween) == 0)
    filesOutput
  else
    filesOutput[(min(filesInBetween) + 1):(max(filesInBetween) - 1)]

  filesInArchive <- unlist(lapply(X = seq_along(filesLines), FUN = function(line) {
    tail(unlist(strsplit(filesLines[[line]], split = " +")), 1)
    # first5trimmed <- unlist(strsplit(filesLines[[line]], split = " +"))[-(1:5)]
    # if (length(first5trimmed) > 1)
    #   first5trimmed <- paste(first5trimmed, collapse = " ")
    # # first5trimmed <- unlist(strsplit(filesLines[[line]], split = "  "))
    # return(first5trimmed)
  }))
  if (isTRUE(any(grepl("\\\\", filesInArchive))))
    filesInArchive <- gsub("\\\\", "/", filesInArchive)

  filesInArchive <- removeDirs(filesInArchive)

  filesInArchive
}



reportTime <- function(stStart, mess, minSeconds) {
  stNow <- Sys.time()
  dt1sec <- difftime(stNow, stStart, units = "secs")
  dt1auto <- difftime(stNow, stStart)
  messagePreProcess(mess, format(dt1auto, units = "auto"), verbose = dt1sec > minSeconds)
  stNow
}


readCheckSumFilePath <- function(checkSumFilePath, destinationPath, filesToChecksum) {
  # a checksums file already existed, need to keep some of it
  cs <- suppressWarnings(try(read.table(checkSumFilePath, header = TRUE), silent = TRUE))
  if (is(cs, "try-error")) {
    # meant that it was an empty CHECKSUMS.txt file -- rebuild it
    cs <- NULL # append <- FALSE
  }
  cs
}

extractFileNOTtoChecksum <- function(cs, destinationPath, filesToChecksum,
                                     algorithms = NULL) {
  setDT(cs)
  files <- makeRelative(filesToChecksum, destinationPath)
  if (is.null(algorithms) || all(is.na(algorithms)) ||
      is.null(cs$algorithm)) {
    # Backward-compat: drop rows for any file we're updating, regardless of
    # algorithm. Used when caller doesn't know which algorithm it's writing.
    out <- cs[!(makeRelative(file, destinationPath) %in% files)]
  } else {
    # Multi-algorithm: only drop rows where (file, algorithm) is being
    # upserted. Rows recording other algorithms for the same file are kept.
    out <- cs[!(makeRelative(file, destinationPath) %in% files &
                  algorithm %in% algorithms)]
  }
  setDF(out)
  out
}



## CHECKSUMS.txt is read, merged and written back here, and many processes can share one (a folder
## several jobs download into, e.g. the shared folder of reproducible.destinationPathShared). The
## write itself is safe (saveViaTemp()), but two read-merge-writes at once lose one process's rows,
## so each holds the file's lock, as a cache entry's tag file rewrite does (CacheTagLockFile()).
## Hidden, so Checksums() does not list it. Callers may hold a .withStashLock(); none is taken inside.
checksumsLockFile <- function(checkSumFilePath) {
  file.path(dirname(checkSumFilePath), paste0(".", basename(checkSumFilePath), suffixLockFile()))
}

appendChecksumsTableWithCS <- function(append, checkSumFilePath, destinationPath,
                                       filesToChecksum, currentFiles, verbose) {
  withLockFile(checksumsLockFile(checkSumFilePath), verbose = verbose,
               appendChecksumsTableWithCSLocked(append, checkSumFilePath, destinationPath,
                                                filesToChecksum, currentFiles, verbose))
}

appendChecksumsTableWithCSLocked <- function(append, checkSumFilePath, destinationPath,
                                             filesToChecksum, currentFiles, verbose) {
  if (append) {
    cs <- readCheckSumFilePath(checkSumFilePath, destinationPath, filesToChecksum)
    if (is.null(cs)) {
      append <- FALSE
    } else {
      # a checksums file already existed, need to keep some of it.
      # Restrict the drop to (file, algorithm) pairs we're writing so other
      # algorithms recorded for the same file (e.g. an md5 row written by
      # pp_remote_hash_check) are preserved alongside the xxhash64 row this
      # call is producing.
      currAlgo <- if (!is.null(currentFiles$algorithm.x)) {
        unique(currentFiles$algorithm.x)
      } else NULL
      nonCurrentFiles <- extractFileNOTtoChecksum(
        cs, destinationPath, filesToChecksum, algorithms = currAlgo
      )
    }
  }

  doWrite <- TRUE
  if (append) { # a checksums file already existed, need to keep some of it
    messStart <- "Appending "
    messagePreProcess(messStart, "checksums to CHECKSUMS.txt. If you see this message repeatedly, ",
                      "you can specify targetFile (and optionally alsoExtract) so it knows ",
                      "what to look for.", verbose = verbose)

    currentFilesToRbind <- currentFilesToChecksumsTable(currentFiles, nonCurrentFiles, verbose = verbose)

    # Sometimes a checksums file doesn't have filesize
    if (!is.null(cs$filesize)) {
      if (!is.character(cs$filesize)) {
        cs$filesize <- as.character(cs$filesize)
      }
    }
    if (identical(cs, as.data.frame(currentFilesToRbind))) {
      doWrite <- FALSE
    }
  } else {
    currentFilesToRbind <- currentFilesToChecksumsTable(currentFiles, verbose = verbose)
  }

  if (doWrite) {
    writeChecksumsTable(as.data.frame(currentFilesToRbind), checkSumFilePath, dots = list())
  }
}


currentFilesToChecksumsTable <- function(currentFiles, nonCurrentFiles = NULL, verbose) {
  currentFilesToRbind <- data.table::as.data.table(currentFiles)
  keepCols <- c("expectedFile", "checksum.x", "algorithm.x", "filesize.x")
  currentFilesToRbind <- currentFilesToRbind[, keepCols, with = FALSE]
  data.table::setnames(currentFilesToRbind,
                       old = keepCols,
                       new = c("file", "checksum", "algorithm", "filesize")
  )
  currentFilesToRbind <- rbindlist(list(nonCurrentFiles, currentFilesToRbind), fill = TRUE)

  # Attempt to not change CHECKSUMS.txt file if nothing new occurred
  currentFilesToRbind <- unique(currentFilesToRbind)
  anyDuplicates <- duplicated(currentFilesToRbind)
  if (any(anyDuplicates)) {
    messagePreProcess("The current targetFile is not the same as the expected targetFile in the ",
                      "CHECKSUMS.txt; appending new entry in CHECKSUMS.txt. If this is not ",
                      "desired, please check files for discrepancies",
                      verbose = verbose
    )
  }
  currentFilesToRbind
}

checkSFWebPage <- function(funPoss, fileExt, feKnown, verbose) {
  if (.requireNamespace("rvest", stopOnFALSE = FALSE)) {
    sfURL <- "https://r-spatial.github.io/sf/articles/sf2.html#guessing-a-driver-for-output"
    tbls_ls <- try({rvest::read_html(sfURL) |>
        rvest::html_nodes("table")  |>
        rvest::html_table(fill = TRUE) } |>
          Cache(verbose = FALSE))
    if (!is(tbls_ls, "try-error")) {
      exts <- tbls_ls[[1]]$extension
      if (isTRUE(any(fileExt %in% exts))) {
        funPoss <- data.frame(fileExt, "sf::st_read", "sf::st_write", "sf") |>
          setNames(names(feKnown))
      }
    } else {
      messagePrepInputs("It looks like the sf article identifying which extensions",
                        "it can read has changed", "\nPlease contact reproducible",
                        "developers citing this message. Currently using:\n",
                        sfURL, verbose = verbose + 1)
    }

  } else {
    messagePrepInputs("`reproducible` does not know the file type passed.\n",
                      "(see reproducible:::.fileExtsKnown() for `prepInputs` known types)\n",
                      "Please run `install.packages('rvest')` to load a broader ",
                      "set of file types that R knows how to read. ",

                      verbose = verbose + 1)
  }
  funPoss
}

dontUses <- list(NULL, "archive", c("archive", "unzip"))

