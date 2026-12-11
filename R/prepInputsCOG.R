#' Fast spatial subsetting of Cloud Optimized GeoTiff (COG) files
#'
#' @description
#' An alternative fast-path inside [prepInputs()] for remote Cloud Optimized GeoTiffs.
#' When a URL points to a COG and the user has specified a spatial subsetting argument
#' (`to`, `cropTo`, or `maskTo`), this function reads only the spatial window of interest
#' via GDAL's `/vsicurl/` virtual filesystem — no full-file download is needed.
#' The returned `SpatRaster` is passed back to `prepInputs` where the normal
#' `postProcess` step (mask, reproject, write) completes the pipeline.
#'
#' This function is called automatically from inside [prepInputs()] when
#' `getOption("reproducible.useCOG")` is `TRUE` (the default). It can also be
#' called directly.
#'
#' @param url Character. An HTTP(S) URL pointing to a GeoTiff file.
#' @param verbose Numeric or Logical. Verbosity level.
#' @param ... Passed through; expected to contain at least one of `to`, `cropTo`,
#'   or `maskTo` (a spatial object defining the area of interest).
#'
#' @return A `SpatRaster` windowed to the bounding box of the `to`/`cropTo`/`maskTo`
#'   object (in the COG's own CRS), or the character string `"NULL"` if any
#'   pre-condition fails (not HTTP, no spatial arg, network error, empty window, etc.).
#'
#' @seealso [prepInputs()], [prepInputsWithTiles()]
#' @keywords internal
prepInputsCOG <- function(url,
                          verbose = getOption("reproducible.verbose", 1),
                          ...) {

  # ---- Pre-conditions: fast exits before any network access ----------------
  if (is.null(url) || !grepl("^https?://", url))
    return("NULL")

  # Strip query/fragment, then require a GeoTiff-style extension. This avoids
  # firing `/vsicurl/` reads against archives (.zip, .tar, .gz, ...) or other
  # non-raster URLs, which would emit a GDAL warning before failing.
  url_path <- sub("[?#].*$", "", url)
  if (!grepl("\\.(tif|tiff|cog|gtiff)$", url_path, ignore.case = TRUE))
    return("NULL")

  dots   <- list(...)
  to_obj <- if (!is.null(dots$to)) dots$to else if (!is.null(dots$cropTo)) dots$cropTo else dots$maskTo
  if (is.null(to_obj))
    return("NULL")

  if (!.requireNamespace("terra", stopOnFALSE = FALSE))
    return("NULL")

  if (!internetExists())
    return("NULL")

  vsicurl_path <- paste0("/vsicurl/", url)

  # From here the url is a remote GeoTiff and `to` is set, so a failure means the whole file
  # is downloaded instead; say so, rather than leaving a long download unexplained.
  fallBack <- function(why) {
    messagePreProcess(.message$cogFallback(why), verbose = verbose)
    "NULL"
  }

  # ---- GDAL settings for the remote read, for this call only ----------------
  # The read is limited by decompressing tiles, so decode with 4 threads (not all cores: this
  # runs on shared machines). Also merge adjacent tile ranges, reuse one HTTP/2 connection
  # (over https only, "2TLS": plain http stays on HTTP/1.1, as some proxies mishandle the
  # upgrade), and don't list the remote "directory" on open. A 300 km x 300 km read of a SCANFI v2
  # layer (100 million cells) went from about 40 s to 8 s. Options the user has set are left alone.
  gdalOpts <- .cogGdalOpts()
  oldGdal <- terra::getGDALconfig(names(gdalOpts))
  gdalOpts <- gdalOpts[!nzchar(oldGdal)]
  if (length(gdalOpts)) {
    terra::setGDALconfig(names(gdalOpts), gdalOpts)
    on.exit(terra::setGDALconfig(names(gdalOpts), ""), add = TRUE)
  }

  # ---- Open metadata-only remote connection --------------------------------
  r_meta <- tryCatch(
    terra::rast(vsicurl_path),
    error = function(e) NULL
  )
  if (is.null(r_meta))
    return(fallBack("the remote file could not be opened"))

  # ---- Reproject to_obj extent into COG's CRS for the window read ----------
  # Both `terra::crs()` and `postProcessTo()` can fail on a system where PROJ
  # is misconfigured (e.g. missing proj.db on macOS), in ways that range from
  # an empty CRS string to an unhandled C-level error. Wrap both, and bail
  # out to the regular `prepInputs` download path on any failure.
  cog_crs <- tryCatch(terra::crs(r_meta), error = function(e) NA_character_)
  if (is.na(cog_crs) || !nzchar(cog_crs))
    return(fallBack("the remote file has no CRS"))
  # Only the extent of `to` is needed; for a raster, see .projectedExtent()
  to_reproj <- tryCatch(
    if (.isGridded(to_obj)) {
      .projectedExtent(to_obj, cog_crs)
    } else {
      postProcessTo(to_obj, to = cog_crs, verbose = verbose - 2)
    },
    error = function(e) NULL
  )
  if (is.null(to_reproj))
    return(fallBack("`to` could not be projected to the remote file's CRS"))
  to_ext <- tryCatch(terra::ext(to_reproj), error = function(e) NULL)
  if (is.null(to_ext))
    return(fallBack("`to` has no extent"))
  # A `to` outside the file would otherwise fall back to downloading all of it, only to crop
  # it to nothing afterwards
  # (compared directly: terra::intersect() is NULL for a zero-area `to`, such as a point, too)
  e1 <- as.vector(terra::ext(r_meta))
  e2 <- as.vector(to_ext)
  if (e2[1] >= e1[2] || e2[2] <= e1[1] || e2[3] >= e1[4] || e2[4] <= e1[3])
    stop(.message$cogNoOverlap(url))

  # ---- Window-crop: GDAL fetches only tile blocks intersecting to_ext ------
  # The /vsicurl/ windowed read can take minutes with no feedback. Writing the
  # crop to a temp file routes it through terra's block loop (one block per
  # source tile-row), which surfaces terra's native progress bar as the remote
  # tiles are fetched -- mirroring the download progress users see on the
  # non-COG path. Enable the bar only when verbose > 0; a very high `progress`
  # threshold suppresses it otherwise. Save/restore the global terra option.
  oldProgress <- terra::terraOptions(print = FALSE)$progress
  on.exit(try(terra::terraOptions(progress = oldProgress), silent = TRUE), add = TRUE)
  terra::terraOptions(progress = if (isTRUE(verbose > 0)) 1L else .Machine$integer.max)
  r_windowed <- tryCatch({
    terra::window(r_meta) <- to_ext
    terra::crop(r_meta, to_ext, filename = tempfile(fileext = ".tif"), overwrite = TRUE)
  }, error = function(e) NULL)

  if (is.null(r_windowed) || terra::ncell(r_windowed) == 0L)
    return(fallBack("the windowed read failed"))

  messagePreProcess(
    "prepInputsCOG: windowed remote read complete (tiled GeoTiff); full postProcess will follow",
    verbose = verbose
  )

  r_windowed
}

# The extent, in `crs`, of the raster `r`, for choosing the window to read. Projecting every
# cell of a 100-million-cell `r` took 7 s. Instead this projects one point per pixel corner
# along each edge, so no edge cell is missed however the edges bend, and joins GDAL's own
# estimate for the geometry (no values), which also samples inside `r` and so catches a pole
# inside it. Under 0.1 s. Errors if an edge point has no position in `crs` (e.g. a global `r`
# into a conic projection), so the caller falls back to a full download.
.projectedExtent <- function(r, crs) {
  r <- terra::rast(r)
  e <- as.vector(terra::ext(r))
  xs <- seq(e[1], e[2], length.out = terra::ncol(r) + 1)
  ys <- seq(e[3], e[4], length.out = terra::nrow(r) + 1)
  # GDAL warns for each point outside the projection's domain; those are caught just below
  pts <- suppressWarnings(
    terra::project(rbind(cbind(xs, e[3]), cbind(xs, e[4]), cbind(e[1], ys), cbind(e[2], ys)),
                   terra::crs(r), crs))
  if (!all(is.finite(pts)))
    stop("`to` has edge points with no position in the remote file's CRS")
  terra::union(terra::ext(pts), terra::ext(terra::project(r, crs)))
}

## GDAL settings for a COG read (see prepInputsCOG). A user agent the user set in
## `reproducible.useragent` goes to GDAL too, as the downloads send it (.dlUserAgent): NRCan's download
## host answers 403 to a range request without a browser one, and the read then falls back to downloading
## the whole file. The package default is not sent; GDAL keeps its own.
.cogGdalOpts <- function() {
  opts <- c(GDAL_NUM_THREADS = "4",
            GDAL_HTTP_MULTIPLEX = "YES", GDAL_HTTP_VERSION = "2TLS",
            GDAL_HTTP_MERGE_CONSECUTIVE_RANGES = "YES",
            GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR", VSI_CACHE = "TRUE")
  ua <- getOption("reproducible.useragent")
  if (!is.null(ua) && nzchar(ua) && !identical(ua, .defaultUserAgent))
    opts <- c(opts, GDAL_HTTP_USERAGENT = ua)
  opts
}
