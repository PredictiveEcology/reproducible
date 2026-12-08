## The CacheGeo family: a ledger of spatial rows (a polygon plus any columns, list-columns included)
## kept in one .rds file, optionally shared through a remote. See ?CacheGeoLedger.

.cacheGeoMatches <- c("intersects", "covers", "within")
.cacheGeoModes <- c("upsert", "append")
.cacheGeoRemoteTypes <- c("auto", "drive", "disk", "url")
.cacheGeoMaxTries <- 3L # a write that finds the remote changed under it merges again this many times

## Per-session state: the ledger files read so far (keyed on path, valid while the file's md5 is
## the same) and whether the old-argument message has been given.
.cacheGeoSession <- new.env(parent = emptyenv())
.cacheGeoSession$reads <- new.env(parent = emptyenv())
.cacheGeoSession$legacyNoted <- FALSE

#' A ledger of spatial rows, shared through a folder or Google Drive
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' A *ledger* is one `.rds` file of spatial rows: a data.frame with a geometry column (and
#' any other columns, including list-columns such as fitted parameters or models). The
#' functions here describe a ledger, read the rows that overlap an area, add rows, and run a
#' computation only for an area the ledger does not yet cover.
#'
#' * `CacheGeoLedger()` describes a ledger. It does no input or output.
#' * `CacheGeoRead()` returns the rows that match an `area`, as an `sf` object in the ledger's
#'   CRS (0 rows if none match). It never writes, never creates a folder and never uploads. If
#'   the ledger has a `remote`, the file is fetched only when its md5 differs from the local
#'   copy's. Reading a file on Google Drive that is shared "Anyone with the link" needs no
#'   Google login.
#' * `CacheGeoWrite()` adds rows. `mode = "upsert"` replaces the rows that have the same key
#'   (or, with no `key`, the same geometry); `mode = "append"` always adds. It reads the
#'   remote again just before writing, writes, pushes only if the content changed, and checks
#'   the push. If another writer changed the remote in between, it merges again, up to 3
#'   times. The whole write is held under a file lock, so writers on one machine (or, on a
#'   shared-disk folder, on every machine that mounts it) take turns. Writing to Google
#'   Drive needs a Google login (see `googledrive::drive_auth()`). Each new row gets a
#'   `writtenAt` column, the time (`POSIXct`, UTC) it was written, replacing any it had; rows
#'   written before this column existed have `NA`. No row can have been written after its file
#'   was last modified, so a reader looking for the newest row of an entry across several
#'   files can read them newest-modified first and stop once its rows are newer than the next file.
#' * `CacheGeo()` reads; if the `area` is not covered by the ledger it calls `compute(area)`,
#'   writes the result and returns the rows. An error in `compute` is an error in `CacheGeo()`.
#'
#' @section Remotes:
#' `remote` can be a folder on a shared disk (e.g. `"/mnt/fast/ledgers"`), a Google Drive
#' folder (a `drive.google.com` URL or a folder id; the folder is created only by
#' `CacheGeoWrite()`), or a read-only URL (the ledger is `remote/file`; `CacheGeoWrite()`
#' stops). With no `remote` the ledger is the local file only.
#'
#' To share a ledger through Google Drive, create a folder, share it "Anyone with the link"
#' as a viewer, and give the folder's URL as `remote` to everyone. Only the people who write
#' need a Google login.
#'
#' @section Offline:
#' When the remote cannot be reached (a connection failure: the host name does not resolve, the
#' connection fails or times out; e.g. on a compute node with no internet), the ledger keeps
#' working on its local file. A read uses the local copy (0 rows if there is none). A write
#' merges into and saves the local file, and records the written rows in a hidden file beside
#' it (`.<file>.unpushed.rds`); no Google login is needed for that. While that file exists the
#' local file is never replaced by the remote copy. The next write that reaches the remote merges
#' the remote, the pending rows and the new rows, pushes, checks the push and deletes the file;
#' a read that reaches the remote returns the remote merged with the pending rows and pushes them
#' too when a Google login is available. `CacheGeoPush()` pushes the pending rows at once, and
#' stops with an error if the remote is still unreachable. Any other error (login, permission,
#' a missing folder) is raised as usual.
#'
#' @section Old arguments of `CacheGeo()`:
#' `targetFile`, `domain`, `FUN` (an unevaluated call that may use `domain` and the named
#' objects in `...`), `cloudFolderID`, `useCloud`, `action`, `bufferOK`, `purge`, `useCache`
#' and `overwrite` are still accepted, with one message per session. `action = "nothing"`
#' writes nothing (it computes `FUN` only when there is no ledger file yet, and returns its
#' rows), `"update"` always calls `FUN` and replaces the rows with the
#' same `polygonID` (or the same geometry), `"append"` adds. Unless `match` is given, the rows
#' are chosen as the old `CacheGeo()` chose them: every row that intersects `domain` (one that
#' only touches it included), and none unless together they cover it; with `bufferOK = TRUE` a
#' gap is closed by buffering the rows by 10 km. As before, the call returns `NULL` when it
#' finds no rows and writes nothing, and the whole ledger after a write. `purge`, `useCache`
#' and `overwrite` are ignored.
#' A `targetFile` that is not `.rds` is written as `.rds`.
#'
#' @param file The ledger's file name, e.g. `"fireSenseParams.rds"`.
#' @param remote `NULL` (a local ledger), a folder on a shared disk, a Google Drive folder
#'   (URL, id, or a `dribble`), or a read-only URL.
#' @param destinationPath The local folder that holds the ledger file (or its local copy).
#' @param key The name of the column that identifies a row, e.g. `"polygonID"`. `NULL` for a
#'   ledger without one.
#' @param remoteType How to treat `remote`. `"auto"` decides from `remote`: a Google Drive URL
#'   or id is `"drive"`, another `http(s)` URL is `"url"`, anything else is `"disk"`. A
#'   folder *name* on Google Drive has to be given as `"drive"`.
#' @param ledger A `CacheGeoLedger` object.
#' @param area The area of interest: an `sf`, `sfc` or `SpatVector` object, in any CRS (it is
#'   transformed to the ledger's). `NULL` asks for the whole ledger and has to be given
#'   explicitly.
#' @param match Which rows to return for the `area`. `"intersects"` (the default): every row
#'   whose polygon overlaps the area. `"covers"`: the overlapping rows, but only when together
#'   they cover the area (otherwise none). `"within"`: the rows whose polygon lies inside the
#'   area.
#' @param tolerance A distance, in the ledger's map units (degrees for a longitude/latitude CRS). A row whose overlap with the area
#'   is gone after shrinking it inward by `tolerance` is a sliver and is not returned; each
#'   one is named in the message. For `"covers"`, gaps that narrow are ignored. For `"within"`,
#'   the area is widened by `tolerance`.
#' @param rows The rows to add: an `sf` or `SpatVector` object, or a data.frame with a
#'   geometry column. They are transformed to the ledger's CRS.
#' @param mode `"upsert"` (default) or `"append"`; see above.
#' @param compute A function of one argument, the `area`, that returns the rows for it (an
#'   `sf` object or a data.frame with a geometry column).
#' @param ... In `CacheGeo()`, the named objects that the old `FUN` call uses. Unnamed
#'   arguments are `ledger`, `area`, `compute`, `match`, `tolerance` and `verbose`, in that
#'   order. `...` comes first so that an object named e.g. `le` is not partially matched to
#'   `ledger`; the arguments after it must be named in full.
#' @param targetFile,domain,FUN,cloudFolderID,useCloud,action,bufferOK,purge,useCache,overwrite
#'   The old arguments of `CacheGeo()`; see above.
#' @param verbose `0` is silent, `1` (default) gives one short message per call, `2` also
#'   prints the rows returned.
#'
#' @return `CacheGeoLedger()` a `CacheGeoLedger` object. `CacheGeoRead()` and `CacheGeo()` an
#'   `sf` object in the ledger's CRS, possibly with 0 rows. `CacheGeoWrite()` the whole ledger
#'   as an `sf` object, invisibly. `CacheGeoPush()` the whole ledger, invisibly (`NULL` if
#'   nothing was pending).
#'
#' @export
#' @examplesIf requireNamespace("sf", quietly = TRUE) && requireNamespace("terra", quietly = TRUE)
#' square <- function(id, x0, x1) {
#'   box <- sf::st_polygon(list(rbind(c(x0, 0), c(x1, 0), c(x1, 10), c(x0, 10), c(x0, 0))))
#'   out <- sf::st_sf(polygonID = id, geometry = sf::st_sfc(box, crs = 32618))
#'   out$params <- I(list(list(fit = id)))
#'   out
#' }
#' led <- CacheGeoLedger("params.rds", destinationPath = tempdir2("cacheGeoEx"), key = "polygonID")
#'
#' # write: one row per key; writing the same key again replaces the row
#' CacheGeoWrite(led, rbind(square("A", 0, 10), square("B", 10, 20)))
#' CacheGeoWrite(led, square("A", 0, 10))
#'
#' # read: the rows that overlap an area; always an sf object, 0 rows if none
#' area <- sf::st_as_sf(sf::st_sfc(sf::st_point(c(12, 5)), crs = 32618) |> sf::st_buffer(2))
#' CacheGeoRead(led, area)$polygonID
#' CacheGeoRead(led, area, match = "covers")$polygonID
#'
#' # read-or-compute: compute() runs only for an area the ledger does not cover
#' area2 <- sf::st_as_sf(sf::st_sfc(sf::st_point(c(25, 5)), crs = 32618) |> sf::st_buffer(2))
#' rows <- CacheGeo(led, area2, compute = function(area) square("C", 20, 30))
#' rows$polygonID
CacheGeoLedger <- function(file, remote = NULL,
                           destinationPath = getOption("reproducible.destinationPath", "."),
                           key = NULL, remoteType = .cacheGeoRemoteTypes) {
  remoteType <- match.arg(remoteType)
  if (isAbsolutePath(file)) {
    destinationPath <- dirname(file)
    file <- basename(file)
  }
  if (is.null(remote)) {
    remoteType <- "none"
  } else {
    if (inherits(remote, "dribble")) remote <- remote$id
    remote <- as.character(remote)
    if (identical(remoteType, "auto")) {
      remoteType <- if (isGoogleDriveURL(remote) || isGoogleID(remote)) "drive" else
        if (grepl("^https?://", remote)) "url" else "disk"
    }
  }
  structure(list(file = file, remote = remote, remoteType = remoteType,
                 destinationPath = destinationPath, key = key,
                 path = file.path(destinationPath, file)),
            class = "CacheGeoLedger")
}

#' @export
print.CacheGeoLedger <- function(x, ...) {
  cat("<CacheGeoLedger> ", x$path, "\n  remote: ",
      if (is.null(x$remote)) "none (local file only)" else paste0(x$remote, " (", x$remoteType, ")"),
      "\n  key: ", if (is.null(x$key)) "none (rows with the same geometry are replaced)" else x$key,
      "\n", sep = "")
  invisible(x)
}

#' @export
#' @rdname CacheGeoLedger
CacheGeoRead <- function(ledger, area, match = .cacheGeoMatches, tolerance = 0,
                         verbose = getOption("reproducible.verbose", 1)) {
  if (missing(area))
    stop("`area` is required; use `area = NULL` to read the whole ledger")
  match <- match.arg(match)
  .geoRead(ledger, area, match, tolerance, verbose)$rows
}

#' @export
#' @rdname CacheGeoLedger
CacheGeoWrite <- function(ledger, rows, mode = .cacheGeoModes,
                          verbose = getOption("reproducible.verbose", 1)) {
  mode <- match.arg(mode)
  if (identical(ledger$remoteType, "url"))
    stop("The ledger's remote (", ledger$remote, ") is a read-only URL; CacheGeoWrite() cannot write ",
         "to it. Use a Google Drive folder or a shared-disk folder as `remote`.")
  rows <- .geoToSf(rows)
  rows$writtenAt <- rep(as.POSIXct(Sys.time(), tz = "UTC"), NROW(rows))
  dir.create(ledger$destinationPath, recursive = TRUE, showWarnings = FALSE)
  .geoWithRemote(ledger, verbose = verbose, expr =
    .geoWithLock(ledger, .geoWriteAttempts(ledger, rows, mode, verbose))
  )
}

#' @export
#' @rdname CacheGeoLedger
CacheGeoPush <- function(ledger, verbose = getOption("reproducible.verbose", 1)) {
  if (!.geoHasPending(ledger)) {
    messagePreProcess("CacheGeoPush: ", ledger$file, ": no pending rows", verbose = verbose)
    return(invisible(NULL))
  }
  .geoWithRemote(ledger, verbose = verbose, expr =
    .geoWithLock(ledger, .geoWriteAttempts(ledger, rows = NULL, mode = "upsert", verbose))
  )
}

#' @export
#' @rdname CacheGeoLedger
CacheGeo <- function(..., ledger, area, compute, match = .cacheGeoMatches, tolerance = 0,
                     verbose = getOption("reproducible.verbose", 1),
                     targetFile = NULL, domain, FUN,
                     destinationPath = getOption("reproducible.destinationPath", "."),
                     useCloud = getOption("reproducible.useCloud", FALSE), cloudFolderID = NULL,
                     purge = FALSE, useCache = getOption("reproducible.useCache"),
                     overwrite = getOption("reproducible.overwrite"),
                     action = c("nothing", "update", "replace", "append"), bufferOK = FALSE) {
  dots <- list(...)
  named <- if (is.null(names(dots))) rep(FALSE, length(dots)) else nzchar(names(dots))
  if (!all(named)) {
    slots <- c("ledger", "area", "compute", "match", "tolerance", "verbose")
    slots <- slots[c(missing(ledger), missing(area), missing(compute), missing(match),
                     missing(tolerance), missing(verbose))]
    if (sum(!named) > length(slots)) stop("Too many unnamed arguments")
    for (i in seq_len(sum(!named))) assign(slots[i], dots[!named][[i]])
    dots <- dots[named]
  }
  legacy <- missing(ledger) || is.character(ledger)
  refit <- FALSE
  if (legacy) {
    if (!missing(ledger)) targetFile <- ledger
    if (is.null(targetFile)) stop("Either targetFile must be supplied")
    action <- match.arg(action)
    .geoLegacyNote()
    ledger <- .geoLegacyLedger(targetFile, destinationPath, useCloud, cloudFolderID)
    match <- if (missing(match)) "legacy" else match.arg(match)
    if (missing(area)) {
      area <- if (missing(domain)) {
        message("Spatial domain is missing; returning entire spatial domain")
        NULL
      } else domain
    }
    if (!missing(FUN)) {
      compute <- .geoLegacyCompute(substitute(FUN), dots, parent.frame())
      refit <- identical(action, "update") # a refit replaces the row of a covered area
    }
  } else {
    match <- match.arg(match)
    if (missing(area)) stop("`area` is required; use `area = NULL` to read the whole ledger")
    if (length(dots)) stop("Unused arguments: ", paste(names(dots), collapse = ", "))
    action <- "update"
  }

  sel <- .geoRead(ledger, area, match, tolerance, verbose, wantCovered = TRUE, bufferOK = bufferOK)
  ## The old CacheGeo() returned NULL whenever it found no rows for the area (no ledger file, or an
  ## area the ledger does not cover) and wrote nothing, and the whole ledger after a write. Callers
  ## test for NULL (`is.data.frame()`), so the old call form keeps those return values.
  if (legacy && !sel$exists) sel$covered <- FALSE # a missing file covers nothing, even with no area
  if (isTRUE(sel$covered)) {
    message(.message$cacheGeoDomainContained)
    if (!refit) return(sel$rows)
  } else if (!sel$exists) {
    message(.message$cacheGeoNoRemoteExists)
  } else {
    message(.message$cacheGeoDomainNotContained)
  }
  noRows <- if (legacy) NULL else sel$rows
  if (missing(compute)) {
    message("FUN is missing; no evaluation possible")
    return(noRows)
  }
  if (identical(action, "nothing")) {
    message("The spatial domain is new, and should be added, but\n")
    message("action was 'nothing'; nothing done")
    ## the old CacheGeo() evaluated FUN, without writing it, when there was no ledger file yet
    return(if (legacy && !sel$exists) .geoToSf(compute(area)) else noRows)
  }

  newRows <- .geoToSf(compute(area))
  if (legacy && is.null(ledger$key) && "polygonID" %in% names(newRows)) ledger$key <- "polygonID"
  merged <- CacheGeoWrite(ledger, newRows, mode = if (identical(action, "append")) "append" else "upsert",
                          verbose = verbose)
  if (legacy) return(merged)
  .geoSelect(merged, area, match, tolerance, verbose, key = ledger$key, bufferOK = bufferOK)$rows
}

## ---- the old CacheGeo() arguments -------------------------------------------------------------

.geoLegacyNote <- function() {
  if (!.cacheGeoSession$legacyNoted) {
    .cacheGeoSession$legacyNoted <- TRUE
    message("CacheGeo(): the arguments targetFile, domain, FUN, cloudFolderID, useCloud, action, ",
            "bufferOK, purge, useCache and overwrite are kept but replaced by CacheGeoLedger(), ",
            "CacheGeoRead(), CacheGeoWrite() and CacheGeo(ledger, area, compute); see ?CacheGeoLedger")
  }
}

.geoIsRds <- function(file) identical(tolower(fs::path_ext(file)), "rds")

.geoLegacyLedger <- function(targetFile, destinationPath, useCloud, cloudFolderID) {
  led <- CacheGeoLedger(targetFile, destinationPath = destinationPath)
  if (!.geoIsRds(led$file)) {
    rdsFile <- paste0(tools::file_path_sans_ext(led$file), ".rds")
    led <- CacheGeoLedger(rdsFile, destinationPath = led$destinationPath)
    warning("Dropping the '.", fs::path_ext(targetFile), "' format, which cannot hold list-columns. ",
            .message$BecauseOfLossOfColumn(led$path))
  }
  remote <- if (!is.null(cloudFolderID)) cloudFolderID else
    if (isTRUE(useCloud)) getOption("reproducible.cloudFolderID") else NULL
  if (!is.null(remote))
    led <- CacheGeoLedger(led$file, remote = remote, destinationPath = led$destinationPath,
                          remoteType = "drive")
  led
}

## `FUN` was an unevaluated call that could use `domain` and the objects in `...`
.geoLegacyCompute <- function(call, objects, callerEnv) {
  env <- list2env(objects, parent = callerEnv)
  function(area) {
    env$domain <- area
    eval(call, envir = env)
  }
}

## ---- reading -----------------------------------------------------------------------------------

## Fetch the remote if it changed, read the file, select the rows. `wantCovered`: also say whether
## the area is covered (the rule of `match = "covers"`), whatever `match` is.
.geoRead <- function(ledger, area, match, tolerance, verbose, wantCovered = FALSE, bufferOK = FALSE) {
  sync <- .geoWithRemote(ledger, verbose = verbose, expr = {
    if (.geoHasPending(ledger) && .geoHasLogin()) .geoPushOnRead(ledger, verbose)
    .geoSync(ledger, verbose)
  })
  if (isTRUE(sync$unreachable))
    messagePreProcess("CacheGeoRead: ", ledger$file, ": remote unreachable, ",
                      if (sync$exists) "using the local copy" else "there is no local copy", verbose = verbose)
  all <- if (sync$exists) .geoLoad(ledger$path, sync$md5) else .geoEmpty()
  sel <- .geoSelect(all, area, match, tolerance, verbose, key = ledger$key, wantCovered = wantCovered,
                    bufferOK = bufferOK)
  messagePreProcess("CacheGeoRead: ", ledger$file, ": ", NROW(sel$rows), " of ", NROW(all),
                    " row(s) matched (", sync$state, ")", verbose = verbose)
  if (!isTRUE(sync$unreachable) && .geoHasPending(ledger))
    messagePreProcess("CacheGeoRead: ", ledger$file, ": rows written offline are kept, not pushed ",
                      "(no Google login); CacheGeoPush() or the next write pushes them", verbose = verbose)
  if (verbose >= 2) print(sel$rows)
  c(sel, list(exists = sync$exists))
}

.geoEmpty <- function() sf::st_sf(geometry = sf::st_sfc())

.geoToSf <- function(x) {
  if (!inherits(x, "sf")) x <- sf::st_as_sf(x)
  checkNameHasGeom(x)
}

## An old file may keep its CRS in a `crs` list-column rather than on the geometry
.geoReadFile <- function(path) {
  x <- if (.geoIsRds(path)) readRDS(path) else sf::st_read(path, quiet = TRUE)
  x <- .geoToSf(x)
  if (is.na(sf::st_crs(x)) && "crs" %in% names(x))
    suppressWarnings(sf::st_crs(x) <- x[["crs"]][[1]])
  x <- x[!sf::st_is_empty(x), ]
  rownames(x) <- NULL
  x
}

## The file is read again only when its md5 is not the one last read.
.geoLoad <- function(path, md5) {
  seen <- get0(path, envir = .cacheGeoSession$reads, inherits = FALSE)
  if (!is.null(seen) && identical(seen$md5, md5)) return(seen$rows)
  rows <- .geoReadFile(path)
  assign(path, list(md5 = md5, rows = rows), envir = .cacheGeoSession$reads)
  rows
}

## `area` as one geometry in the ledger's CRS. An area with no CRS is taken to be in the ledger's.
.geoAreaGeometry <- function(area, crs) {
  if (!inherits(area, c("sf", "sfc"))) area <- sf::st_as_sf(area)
  if (is.na(sf::st_crs(area))) {
    sf::st_crs(area) <- crs
  } else if (!is.na(crs) && sf::st_crs(area) != crs) {
    area <- sf::st_transform(area, crs)
  }
  sf::st_union(sf::st_geometry(area))
}

## Is this geometry, shrunk inward by `tolerance`, empty? With `tolerance = 0` a line or a point
## (two polygons that only touch) counts as empty: it has no area.
.geoShrunkEmpty <- function(geom, tolerance) {
  if (tolerance > 0) return(sf::st_is_empty(sf::st_buffer(geom, -tolerance)))
  sf::st_is_empty(geom) | sf::st_dimension(geom) %in% c(0L, 1L)
}

## Rows that overlap `areaGeom`, less the slivers; the slivers are named in a message
.geoOverlaps <- function(rows, areaGeom, tolerance, key, verbose) {
  hit <- lengths(sf::st_intersects(rows, areaGeom)) > 0
  geom <- sf::st_geometry(rows)
  sliver <- vapply(which(hit), function(i)
    all(.geoShrunkEmpty(sf::st_intersection(geom[i], areaGeom), tolerance)), logical(1))
  dropped <- which(hit)[sliver]
  hit[dropped] <- FALSE
  if (length(dropped) && tolerance > 0) {
    ids <- if (!is.null(key) && key %in% names(rows)) rows[[key]][dropped] else dropped
    messagePreProcess("CacheGeoRead: tolerance ", format(tolerance), " dropped sliver polygon(s): ",
                      paste(ids, collapse = ", "), verbose = verbose)
  }
  hit
}

## `match = "legacy"` is the rule of the old CacheGeo() (its `bufferOK` too), used by a call with
## the old arguments and no `match`: every row that intersects the area, touching included, with
## no sliver dropped, and none unless together they cover it.
.geoSelect <- function(all, area, match, tolerance, verbose, key = NULL, wantCovered = FALSE,
                       bufferOK = FALSE) {
  if (is.null(area)) return(list(rows = all, covered = TRUE))
  if (!NROW(all)) return(list(rows = all, covered = FALSE))
  if (is.function(tolerance)) tolerance <- tolerance(all)
  .geoPlanar({
    areaGeom <- .geoAreaGeometry(area, sf::st_crs(all))
    if (identical(match, "within")) {
      widened <- if (tolerance > 0) sf::st_buffer(areaGeom, tolerance) else areaGeom
      list(rows = all[lengths(sf::st_within(sf::st_geometry(all), widened)) > 0, ], covered = NA)
    } else if (identical(match, "legacy")) {
      rows <- all[lengths(sf::st_intersects(sf::st_geometry(all), areaGeom)) > 0, ]
      covered <- .geoCovered(rows, areaGeom, tolerance, bufferOK = bufferOK)
      if (!covered) rows <- rows[integer(0), ]
      list(rows = rows, covered = covered)
    } else {
      rows <- all[.geoOverlaps(all, areaGeom, tolerance, key, verbose), ]
      covered <- if (identical(match, "covers") || wantCovered) .geoCovered(rows, areaGeom, tolerance) else NA
      if (identical(match, "covers") && !covered) rows <- rows[integer(0), ]
      list(rows = rows, covered = covered)
    }
  })
}

## Is `areaGeom` covered by the union of `rows`, apart from gaps narrower than `tolerance`?
## `bufferOK`: or by the union of the rows buffered by 10 km (the old CacheGeo() rule).
.geoCovered <- function(rows, areaGeom, tolerance, bufferOK = FALSE) {
  if (!NROW(rows)) return(FALSE)
  geomOnly <- sf::st_sf(geometry = sf::st_geometry(rows))
  extractPolygonIfWithin(domain = sf::st_sf(geometry = areaGeom), existingObjSF = geomOnly,
                         bufferOK = bufferOK, existingObj = geomOnly, verbose = FALSE,
                         tolerance = tolerance)$domainExisted
}

#' List the files of a Google Drive folder, with or without a Google login
#'
#' The files of a Google Drive folder (e.g. the folder of a [CacheGeoLedger()]'s ledgers), as `name` and
#' `modifiedTime`. A folder shared "Anyone with the link" is listed with no Google login, as
#' [CacheGeoRead()] reads a file of it: a loaded token, else a configured identity, else anonymous.
#' With `destinationPath` each listing is saved there, so a run with no internet (a compute node) gets
#' the same files. The listing is not recursive: files in a subfolder are not listed.
#'
#' @param remote The Google Drive folder: a URL, an id or a `dribble`.
#' @param destinationPath A local folder in which to save the listing (hidden file
#'   `.ledgerListing_<folder id>.rds`), or `NULL` to save nothing and have no offline fallback.
#' @param verbose Passed on to the Google login messages.
#' @return A `data.frame` with the character columns `name` and `modifiedTime` (as Google Drive gives it, an ISO
#'   time that sorts as text). When Google Drive cannot be reached ([isConnectionError()]) and a listing was saved
#'   in `destinationPath`, that listing, with a message. Any other error is raised.
#' @export
CacheGeoLs <- function(remote, destinationPath = NULL, verbose = getOption("reproducible.verbose", 1)) {
  ledger <- CacheGeoLedger(".ledgerListing", remote = remote, remoteType = "drive",
                           destinationPath = if (is.null(destinationPath)) "." else destinationPath)
  saved <- if (!is.null(destinationPath))
    file.path(destinationPath, paste0(".ledgerListing_", googledrive::as_id(ledger$remote), ".rds"))
  tryCatch(.geoWithRemote(ledger, verbose = verbose, expr = {
    files <- driveLs(.geoDriveFolder(ledger, create = FALSE), verbose = 0)
    files <- data.frame(name = files$name,
                        modifiedTime = vapply(files$drive_resource, `[[`, character(1), "modifiedTime"))
    if (!is.null(saved)) {
      dir.create(destinationPath, recursive = TRUE, showWarnings = FALSE)
      saveViaTemp(files, saved)
    }
    files
  }), error = function(e) {
    if (!isConnectionError(e) || is.null(saved) || !file.exists(saved)) stop(e)
    messagePreProcess("CacheGeoLs(): Google Drive cannot be reached; using the file list saved ",
                      file.mtime(saved), verbose = verbose)
    readRDS(saved)
  })
}

## ---- remotes -----------------------------------------------------------------------------------

## Google Drive reads need no login for a file shared "Anyone with the link"; googledrive is left
## anonymous then. A write needs one (see .geoRequireLogin()).
.geoWithRemote <- function(ledger, verbose, expr) {
  .cacheGeoSession$login <- TRUE
  if (identical(ledger$remoteType, "drive")) {
    .requireNamespace("googledrive", stopOnFALSE = TRUE, messageStart = "to use google drive files")
    mode <- .gdrivePrepareAuth(ledger$remote, verbose = verbose - 1)
    on.exit(.gdriveRestoreAuth())
    .cacheGeoSession$login <- identical(mode, "token")
    on.exit(.cacheGeoSession$login <- TRUE, add = TRUE)
  }
  force(expr)
}

## Is there a Google login (always, for a remote that is not Google Drive)? Set by .geoWithRemote().
.geoHasLogin <- function() isTRUE(.cacheGeoSession$login)

## A write needs a login only when it reaches Drive, so this is asked after the remote answered: a
## write while offline never gets here.
.geoRequireLogin <- function() {
  if (!.geoHasLogin())
    stop("CacheGeoWrite() to Google Drive needs a Google login: run googledrive::drive_auth() first. ",
         "(Reading a file shared 'Anyone with the link' does not.)")
}

## ---- an unreachable remote ---------------------------------------------------------------------

#' Is an error a failure to reach the server?
#'
#' `TRUE` when an error says the host could not be resolved or connected to, or the connection
#' timed out, or googledrive found no Google credentials at all ("Can't get Google credentials"):
#' what a download or Google Drive call gives on a machine with no internet or no login, such as
#' a compute node. `FALSE` for a refusal (no permission, no such file), which a local copy does
#' not fix. The [CacheGeoLedger()] functions use it to fall back to the local copy of a
#' ledger; packages can use it the same way around their own remote calls.
#'
#' @param e A condition, as caught by [tryCatch()].
#' @return `TRUE` or `FALSE`.
#' @export
#' @examples
#' isConnectionError(simpleError("Could not resolve host: www.googleapis.com"))
#' isConnectionError(simpleError("Client error: (403) Forbidden"))
isConnectionError <- function(e) {
  msg <- conditionMessage(e)
  if (!is.null(e$parent)) msg <- paste(msg, conditionMessage(e$parent))
  grepl(paste0("could(n't| not) resolve host|failed to connect|could(n't| not) connect to server|",
               "timeout was reached|can.t get google credentials"), msg, ignore.case = TRUE)
}

## Evaluate `expr`: list(value) if it ran, NULL if the remote could not be reached. Any other error
## is raised as it was.
.geoReach <- function(expr) {
  tryCatch(list(value = expr), error = function(e) if (isConnectionError(e)) NULL else stop(e))
}

## The rows written while the remote was unreachable, as a list of list(rows, mode) in the order
## written, in a hidden file beside the local file (prepInputs() lists that folder).
.geoPendingPath <- function(ledger) file.path(ledger$destinationPath, paste0(".", ledger$file, ".unpushed.rds"))

.geoHasPending <- function(ledger) file.exists(.geoPendingPath(ledger))

.geoAddPending <- function(ledger, rows, mode) {
  path <- .geoPendingPath(ledger)
  entries <- if (file.exists(path)) readRDS(path) else list()
  entries[[length(entries) + 1L]] <- list(rows = as.data.frame(rows), mode = mode)
  saveViaTemp(entries, path)
}

#' Save an object to a file so a reader never sees it half-written
#'
#' `saveViaTemp()` writes `x` to a temporary file in a hidden folder of its own beside `path`, under
#' the file name of `path`, and then moves it over `path`. `path` therefore holds either the previous
#' complete file or the new complete file, never a partial one, and is never removed while it is
#' replaced. Another process reading `path` at the same time, and a hard link at `path`, are both
#' safe. If the save fails, the temporary files are removed and `path` is left as it was.
#'
#' Files the save makes beside the temporary file (e.g. `.aux.xml`, or the `.shx`, `.dbf`, `.prj`
#' and `.cpg` of a shapefile) are moved beside `path` under the same names. The folder of `path`
#' itself is never listed, so a save costs the same in a folder of millions of files.
#'
#' With `writer = NULL` the save function comes from the extension of `path`, as for
#' `prepInputs()` (`reproducible:::.fileExtsKnown()`): `rds` `saveRDS`, `qs2` `qs2::qs_save`,
#' `tif`, `asc` and `grd` `terra::writeRaster`, `shp` and `gpkg` `sf::st_write` (an `sf` object)
#' or `terra::writeVector` (a `SpatVector`), and `csv` `data.table::fwrite` (an object that is not
#' spatial). Use `writer` for anything else.
#'
#' @param x The object to save.
#' @param path Character (length 1). The file to create or replace.
#' @param ... Passed to the save function, e.g. `datatype = "INT2U"` for a raster.
#' @param writer `NULL` (the save function is chosen from the extension of `path`) or a function
#'   `function(x, file, ...)` that saves `x` to `file`, such as `saveRDS` or
#'   `function(x, file) writeLines(x, file)`.
#'
#' @return With `writer = NULL`, a `SpatRaster` or `SpatVector` re-opened from `path` (what the save
#'   function returns points at the temporary file); otherwise `path`, invisibly.
#' @export
#' @examples
#' f <- tempfile(fileext = ".rds")
#' saveViaTemp(1:3, f)
#' readRDS(f)
#'
#' ## a function of your own, for a format the extension does not decide
#' saveViaTemp("some text", tempfile(fileext = ".txt"), writer = function(x, file) writeLines(x, file))
saveViaTemp <- function(x, path, ..., writer = NULL) {
  ext <- tools::file_ext(path)
  fromTable <- is.null(writer)
  if (fromTable) {
    fe <- .fileExtsKnown()
    saveFun <- fe$saveFun[fe$extension == tolower(ext)][1]
    if (identical(tolower(ext), "csv") && !.isSF(x) && !.isSpat(x)) saveFun <- "data.table::fwrite"
    ## the table names one vector writer per extension; the class of `x` decides which applies
    if (saveFun %in% c("sf::st_write", "terra::writeVector") && !is.na(saveFun))
      saveFun <- if (.isSF(x)) "sf::st_write" else "terra::writeVector"
    if (is.na(saveFun) || !nzchar(saveFun))
      stop("saveViaTemp() has no save function for the extension '", ext, "'; give `writer`")
    writer <- eval(parse(text = saveFun))
    if (saveFun %in% c("sf::st_write", "terra::writeVector")) # the layer is named for the file
      writer <- local({w <- writer; function(x, file, ...) w(x, file, layer = tools::file_path_sans_ext(basename(path)), ...)})
  }
  ## The temporary file is alone in a hidden folder beside `path`, under the name of `path`. What
  ## the writer made is then found by listing that folder, never the folder of `path`: listing a
  ## cache folder of millions of files took 20 s on a network file system, for every save.
  tmpDir <- tempfile(pattern = paste0(".", basename(path), "."), tmpdir = dirname(path))
  if (!dir.create(tmpDir)) stop("could not create a temporary folder beside ", path)
  on.exit(unlink(tmpDir, recursive = TRUE), add = TRUE)
  tmp <- file.path(tmpDir, basename(path))
  writer(x, tmp, ...)
  if (!file.exists(tmp)) stop("the save function did not create ", path)
  fns <- list.files(tmpDir, all.files = TRUE, full.names = TRUE, no.. = TRUE)
  fns <- fns[!dir.exists(fns)]
  to <- file.path(dirname(path), basename(fns))
  for (i in order(basename(fns) == basename(tmp))) # the file itself last
    if (!.renameOver(fns[i], to[i])) stop("could not place ", to[i])
  if (!fromTable) invisible(path) # a function of the caller's: it knows what it wrote
  else if (.isSpatRaster(x)) terra::rast(path)
  else if (.isSpatVector(x)) terra::vect(path)
  else if (inherits(x, "Raster")) if (nlayers2(x) == 1L) raster::raster(path) else raster::brick(path)
  else invisible(path)
}

.geoClearPending <- function(ledger) unlink(.geoPendingPath(ledger))

## `current` with the pending writes applied, in order, as they would have been
.geoReplayPending <- function(ledger, current) {
  Reduce(function(cur, e) .geoMerge(cur, .geoToSf(e$rows), ledger$key, e$mode),
         readRDS(.geoPendingPath(ledger)), current)
}

## A read that finds pending rows and a login: push them. They stay pending if the remote cannot be
## reached or the push fails.
.geoPushOnRead <- function(ledger, verbose) {
  tryCatch(
    .geoWithLock(ledger, .geoWriteAttempts(ledger, rows = NULL, mode = "upsert", verbose)),
    error = function(e) messagePreProcess("CacheGeoRead: ", ledger$file, ": rows written offline not ",
                                          "pushed: ", conditionMessage(e), verbose = verbose))
  invisible(NULL)
}

## One writer at a time: the read, merge, save and push of a write are all held under one lock
## across processes, so no writer merges onto a ledger another is about to replace. A shared-disk
## ledger is locked beside the remote file, which every machine that mounts it sees. A Google
## Drive ledger is locked in this user's cache directory, keyed on the file name, so every
## process of this user on this machine shares the lock whatever its `destinationPath`; writers on
## other machines are not held by it. A local-only ledger is locked beside the file.
.geoWithLock <- function(ledger, expr) {
  lockFile <- paste0(ledger$file, suffixLockFile())
  lockPath <- switch(ledger$remoteType,
    disk = {
      dir.create(ledger$remote, recursive = TRUE, showWarnings = FALSE)
      file.path(ledger$remote, lockFile)
    },
    drive = file.path(tools::R_user_dir("reproducible", "cache"), "CacheGeo", lockFile),
    none = file.path(ledger$destinationPath, paste0(".", lockFile)), # hidden: prepInputs lists this folder
    NULL)
  if (is.null(lockPath)) return(expr)
  withLockFile(lockPath, expr)
}

## The Drive folder as a dribble. NULL if it does not exist and `create` is FALSE.
.geoDriveFolder <- function(ledger, create) {
  folder <- suppressWarnings(checkAndMakeCloudFolderID(ledger$remote, create = FALSE, verbose = 0))
  if (!is(folder, "dribble") && isTRUE(create))
    folder <- suppressWarnings(checkAndMakeCloudFolderID(ledger$remote, create = TRUE, verbose = 0))
  if (is(folder, "dribble")) folder else NULL
}

## The ledger file on a shared-disk remote
.geoRemoteFile <- function(ledger) file.path(ledger$remote, ledger$file)

.geoFileUrl <- function(ledger) {
  if (identical(basename(ledger$remote), ledger$file)) ledger$remote else
    paste0(sub("/$", "", ledger$remote), "/", ledger$file)
}

## Does the ledger file exist on the remote, what is its md5 and where can it be fetched from?
## `md5` is NULL when the remote cannot say (a URL; prepInputs() then checks it with its hash sidecars).
.geoRemoteState <- function(ledger) {
  none <- list(exists = FALSE, md5 = NULL, url = NULL)
  switch(ledger$remoteType,
    none = none,
    disk = {
      p <- .geoRemoteFile(ledger)
      if (file.exists(p)) list(exists = TRUE, md5 = digest::digest(file = p), url = p) else none
    },
    url = list(exists = TRUE, md5 = NULL, url = .geoFileUrl(ledger)),
    drive = {
      folder <- .geoDriveFolder(ledger, create = FALSE)
      if (is.null(folder)) return(none)
      files <- driveLs(folder, name = ledger$file, verbose = 0)
      files <- files[files$name %in% ledger$file, ]
      if (!NROW(files)) return(none)
      resources <- files$drive_resource
      modified <- vapply(resources, `[[`, character(1), "modifiedTime") # ISO times sort as text
      latest <- resources[[order(modified, decreasing = TRUE)[1]]]
      list(exists = TRUE, md5 = latest$md5Checksum, url = latest$webViewLink, id = latest$id)
    })
}

## Make the local file the remote one. Returns where the local file stands afterwards. If the
## remote cannot be reached the local file is left as it is (`unreachable`). While rows are pending
## the remote copy is merged with them, not put over the local file.
.geoSync <- function(ledger, verbose) {
  localMd5 <- function() if (file.exists(ledger$path)) digest::digest(file = ledger$path)
  md5 <- localMd5()
  unreachable <- list(exists = !is.null(md5), md5 = md5, remoteMd5 = NULL, state = "remote unreachable",
                      unreachable = TRUE)
  reach <- .geoReach(.geoRemoteState(ledger))
  if (is.null(reach)) return(unreachable)
  remote <- reach$value
  pending <- .geoHasPending(ledger)
  state <- if (is.null(ledger$remote)) "local file" else "no file on the remote yet"
  if (remote$exists) {
    if (!pending && !is.null(md5) && identical(md5, remote$md5)) {
      state <- "up to date"
    } else {
      fetchTo <- ledger
      if (pending) { # not over the local file, which holds the pending rows
        fetchTo$path <- tempfile(pattern = paste0(".", ledger$file, "."), tmpdir = dirname(ledger$path), fileext = ".rds")
        on.exit(unlink(fetchTo$path))
      }
      fetched <- .geoReach({
        .geoFetch(fetchTo, remote, verbose)
        if (pending) {
          merged <- .geoReplayPending(ledger, .geoReadFile(fetchTo$path))
          .geoSave(merged, ledger$path, md5)
        }
      })
      if (is.null(fetched)) return(unreachable)
      state <- if (pending) "remote merged with the rows written offline" else
        if (identical(md5, localMd5())) "up to date" else "downloaded"
      md5 <- localMd5()
    }
  }
  list(exists = !is.null(md5), md5 = md5, remoteMd5 = remote$md5, state = state)
}

## Put the remote ledger file at `ledger$path`
.geoFetch <- function(ledger, remote, verbose) {
  if (identical(ledger$remoteType, "disk")) {
    .copyViaTemp(remote$url, ledger$path)
  } else if (identical(ledger$remoteType, "drive")) {
    ## The md5 differs, so fetch. Not through prepInputs(): it keeps a local copy that matches
    ## its own CHECKSUMS.txt (or the destinationPathShared one), which is the old ledger here.
    .geoDriveDownload(remote$id, ledger$path, url = remote$url)
  } else {
    dir.create(ledger$destinationPath, recursive = TRUE, showWarnings = FALSE)
    ## A URL has no md5 to compare: prepInputs() decides from its hash sidecar.
    prepInputs(url = remote$url, targetFile = ledger$file, destinationPath = ledger$destinationPath,
               fun = NA, overwrite = FALSE, useCache = FALSE, verbose = verbose - 2)
  }
  invisible(NULL)
}

## Download the Drive file `id` over `path`, by a rename, so `path` is never partly written and a
## hard link at `path` (e.g. to a destinationPathShared copy) is replaced, not written through.
## The access is recorded in the url ledger (`url` is the file's Drive link), as it does not go
## through prepInputs().
.geoDriveDownload <- function(id, path, url) {
  logUrlAccess(url, fn = "CacheGeo", targetFile = basename(path), destinationPath = dirname(path))
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = paste0(".", basename(path), "."), tmpdir = dirname(path))
  on.exit(unlink(tmp))
  .gdriveRetry(googledrive::with_drive_quiet(
    googledrive::drive_download(googledrive::as_id(id), path = tmp, overwrite = TRUE)))
  if (!file.rename(tmp, path)) stop("Could not replace ", path)
  invisible(path)
}

.geoPush <- function(ledger) {
  switch(ledger$remoteType,
    disk = .copyViaTemp(ledger$path, .geoRemoteFile(ledger)),
    drive = {
      folder <- .geoDriveFolder(ledger, create = TRUE)
      pushed <- .gdriveRetry(googledrive::drive_put(media = ledger$path,
                                                    path = googledrive::as_id(folder$id),
                                                    name = ledger$file))
      logUrlAccess(googledrive::drive_link(pushed), fn = "CacheGeoWrite", targetFile = ledger$file,
                   destinationPath = dirname(ledger$path))
    })
  invisible(NULL)
}

## ---- writing -----------------------------------------------------------------------------------

## Sync, merge, save, push, check the push; merge again if another writer got in between.
.geoWriteAttempts <- function(ledger, rows, mode, verbose) {
  for (attempt in seq_len(.cacheGeoMaxTries)) {
    sync <- .geoSync(ledger, verbose)
    current <- if (sync$exists) .geoLoad(ledger$path, sync$md5) else .geoEmpty()
    if (isTRUE(sync$unreachable)) {
      if (is.null(rows))
        stop("CacheGeoPush: ", ledger$file, ": the remote (", ledger$remote, ") is unreachable; ",
             "the pending rows are kept in ", .geoPendingPath(ledger))
      merged <- .geoMerge(current, rows, ledger$key, mode)
      .geoSave(merged, ledger$path, sync$md5)
      .geoAddPending(ledger, rows, mode)
      messagePreProcess("CacheGeoWrite: ", ledger$file, ": ", NROW(merged), " row(s), remote unreachable; ",
                        "saved locally, not pushed (CacheGeoPush() or the next write pushes them)",
                        verbose = verbose)
      return(invisible(merged))
    }
    if (!is.null(ledger$remote)) .geoRequireLogin()
    merged <- if (is.null(rows)) current else .geoMerge(current, rows, ledger$key, mode)
    localMd5 <- .geoSave(merged, ledger$path, sync$md5)
    if (is.null(ledger$remote) || identical(localMd5, sync$remoteMd5)) {
      .geoClearPending(ledger)
      messagePreProcess("CacheGeoWrite: ", ledger$file, ": ", NROW(merged), " row(s)",
                        if (identical(localMd5, sync$md5)) ", unchanged" else ", written", verbose = verbose)
      return(invisible(merged))
    }
    .geoPush(ledger)
    if (identical(.geoRemoteState(ledger)$md5, localMd5)) {
      .geoClearPending(ledger)
      messagePreProcess("CacheGeoWrite: ", ledger$file, ": ", NROW(merged), " row(s), pushed to ",
                        ledger$remote, verbose = verbose)
      return(invisible(merged))
    }
    messagePreProcess("CacheGeoWrite: ", ledger$file, " changed on the remote during the write; ",
                      "merging again (", attempt, " of ", .cacheGeoMaxTries, ")", verbose = verbose)
  }
  stop("CacheGeoWrite: ", ledger$file, " kept changing on ", ledger$remote, "; gave up after ",
       .cacheGeoMaxTries, " attempts")
}

## Which rows of `current` do `rows` replace? Same key; with no key, same geometry.
.geoReplaced <- function(current, rows, key) {
  if (!NROW(current)) return(logical(0))
  if (is.null(key)) return(rowSums(sf::st_equals(current, rows, sparse = FALSE)) > 0)
  if (!key %in% names(rows)) stop("The new rows have no `", key, "` column (the ledger's key)")
  if (!key %in% names(current)) return(rep(FALSE, NROW(current)))
  current[[key]] %in% rows[[key]]
}

## Polygons and multipolygons are kept as multipolygons, each side before they are joined, so a row
## that is not changed is saved as it was.
.geoMultiPolygon <- function(geom) {
  if (all(sf::st_geometry_type(geom) %in% c("POLYGON", "MULTIPOLYGON")))
    sf::st_cast(geom, "MULTIPOLYGON") else geom
}

.geoMerge <- function(current, rows, key, mode) {
  before <- current
  if (!NROW(current)) current <- rows[integer(0), ] # nothing yet: the ledger takes the new rows' CRS
  crs <- sf::st_crs(current)
  if (!is.na(crs) && !is.na(sf::st_crs(rows)) && sf::st_crs(rows) != crs)
    rows <- sf::st_transform(rows, crs)
  keep <- if (identical(mode, "upsert")) !.geoReplaced(current, rows, key) else rep(TRUE, NROW(current))
  current <- current[keep, ]
  ## rbindlist() takes the data.frames as they are. Not as.data.table() or copy(): they stop on a
  ## list-column that holds an ALTREP object read back from an rds (an xgboost model). setDF(), not
  ## as.data.frame(), which copy()s: a copied xgboost model is a new one, so the rows returned
  ## would no longer be identical to those `compute` returned.
  attrs <- data.table::setDF(data.table::rbindlist(
    list(sf::st_drop_geometry(current), sf::st_drop_geometry(rows)), fill = TRUE, use.names = TRUE))
  geom <- c(.geoMultiPolygon(sf::st_geometry(current)), .geoMultiPolygon(sf::st_geometry(rows)))
  merged <- sf::st_sf(attrs, geometry = geom)
  if (!is.null(key) && key %in% names(merged)) merged <- merged[order(merged[[key]]), ]
  rownames(merged) <- NULL
  ## Rewriting rows as they are changes only their `writtenAt`: keep the ledger, so nothing is pushed
  noStamp <- function(x) x[, setdiff(names(x), "writtenAt")]
  if (NROW(before) && identical(noStamp(merged), noStamp(before))) before else merged
}

## Save to a temporary name and rename over the file, unless the content is what is already there.
## Returns the md5 of the file.
.geoSave <- function(rows, path, currentMd5) {
  tmp <- tempfile(pattern = paste0(".", basename(path), "."), tmpdir = dirname(path))
  saveRDS(as.data.frame(rows), tmp)
  md5 <- digest::digest(file = tmp)
  if (identical(md5, currentMd5)) unlink(tmp) else file.rename(tmp, path)
  md5
}
