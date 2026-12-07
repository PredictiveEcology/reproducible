utils::globalVariables(c(
  "..cnNotPaths", "..cnPaths"
))

################################################################################
#' Create reproducible digests of objects in R
#'
#' Not all aspects of R objects are captured by current hashing tools in R
#' (e.g. `digest::digest`, `knitr` caching, `archivist::cache`).
#' This is mostly because many objects have "transient"
#' (e.g., functions have environments), or "disk-backed" features.
#' Since the goal of using reproducibility is to have tools that are not session specific,
#' this function attempts to strip all session specific information so that the digest
#' works between sessions and operating systems.
#' It is tested under many conditions and object types, there are bound to be others that don't
#' work correctly.
#'
#' @section Classes:
#'
#' `Raster*` objects have the potential for disk-backed storage, thus, require more work.
#' Also, because `Raster*` can have a built-in representation for having their data content
#' located on disk, this format will be maintained if the raster already is file-backed,
#' i.e., to create `.tif` or `.grd` backed rasters, use `writeRaster` first,
#' then `Cache`.
#' The \file{.tif} or \file{.grd} will be copied to the \file{raster/} subdirectory of the
#' `cachePath`.
#' Their RAM representation (as an R object) will still be in the usual  \file{cacheOutputs/}
#' (or formerly \file{gallery/}) directory.
#' For `inMemory` raster objects, they will remain as binary `.RData` files.
#'
#' Functions (which are contained within environments) are
#' converted to a text representation via a call to `format(FUN)`.
#'
#' Objects contained within a list or environment are recursively hashed
#' using [digest::digest()], while removing all references to
#' environments.
#'
#' Character strings are first assessed with `dir.exists` and `file.exists`
#' to check for paths. If they are found to be paths, then the path is hashed with
#' only its filename via `basename(filename)`. If it is actually a path, we suggest
#' using `asPath(thePath)`
#'
#' @param object an object to digest.
#'
#' @param objects Optional character vector indicating which objects are to
#'                be considered while making digestible. This argument is not used
#'                in the default cases; the only known method that uses this
#'                in the default cases; the only known method that uses this
#'                argument is the `simList` class from `SpaDES.core`.
#'
#' @inheritParams Cache
#'
#' @return A hash i.e., digest of the object passed in.
#'
#' @author Eliot McIntire
#' @export
#' @importFrom digest digest
#' @keywords internal
#' @rdname robustDigest
#' @examples
#'
#' a <- 2
#' tmpfile1 <- tempfile()
#' tmpfile2 <- tempfile()
#' tmpfile3 <- tempfile(fileext = ".grd")
#' tmpfile4 <- tempfile(fileext = ".grd")
#' save(a, file = tmpfile1)
#' save(a, file = tmpfile2)
#'
#' # treats as character string, so 2 filenames are different
#' digest::digest(tmpfile1)
#' digest::digest(tmpfile2)
#'
#' # tests to see whether character string is representing a file
#' .robustDigest(tmpfile1)
#' .robustDigest(tmpfile2) # same
#'
#' # if you tell it that it is a path, then you can decide if you want it to be
#' #  treated as a character string or as a file path
#' .robustDigest(asPath(tmpfile1), quick = TRUE)
#' .robustDigest(asPath(tmpfile2), quick = TRUE) # different because using file info
#'
#' .robustDigest(asPath(tmpfile1), quick = FALSE)
#' .robustDigest(asPath(tmpfile2), quick = FALSE) # same because using file content
#'
#' # SpatRasters are have pointers
#' if (requireNamespace("terra", quietly = TRUE)) {
#'   r <- terra::rast(system.file("ex/elev.tif", package = "terra"))
#'   r3 <- terra::deepcopy(r)
#'   r1 <- terra::writeRaster(r, filename = tmpfile3)
#'
#'   digest::digest(r)
#'   digest::digest(r3) # different but should be same
#'   .robustDigest(r1)
#'   .robustDigest(r3) # same... data & metadata are the same
#'
#'   # note, this is not true for comparing memory and file-backed rasters
#'   .robustDigest(r)
#'   .robustDigest(r1) # different
#' }
#'
setGeneric(".robustDigest", function(object, .objects = NULL,
                                     length = getOption("reproducible.length", Inf),
                                     algo = "xxhash64",
                                     quick = getOption("reproducible.quick", FALSE),
                                     classOptions = list(), ...) {
  standardGeneric(".robustDigest")
})

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "ANY",
  definition = function(object, .objects, length, algo, quick, classOptions) {
    # browser(expr = exists("._robustDigest_1"))
    if (inherits(object, "quosure")) { # can't get this class from rlang via importClass rlang quosure
      if (!requireNamespace("rlang")) stop("Please `install.packages('rlang')`")
      object <- rlang::eval_tidy(object)
    }

    if (inherits(object, "Spatial")) {
      object <- .removeCacheAtts(object)
      if (inherits(object, "SpatialPoints")) {
        forDig <- as.data.frame(object)
      } else {
        forDig <- object
      }
      # The following Rounding is necessary to make digest equal on linux and windows
      if (inherits(forDig, "SpatialPolygonsDataFrame")) {
        bbb <- unlist(lapply(as.data.frame(forDig), is.numeric))
        if (sum(bbb)) {
          bbbWh <- which(bbb)
          for (i in bbbWh) { # changed because may not have correct names, can be NAs, Eliot March 2019
            #  Error was: Error in round(in[[i]], 4) :
            # non-numeric argument to mathematical function
            forDig[[i]] <- round(forDig[[i]], 4)
          }
        }
      }
    } else if (inherits(object, "Raster")) {
      object <- .removeCacheAtts(object)

      dig <- suppressWarnings(
        .digestRasterLayer(object, length = length, algo = algo, quick = quick)
      )
      forDig <- unlist(dig)
    } else if (inherits(object, "cluster")) { # can't get this class from parallel via importClass parallel cluster
      forDig <- NULL
    } else if (.isSpatRaster(object)) {
      if (!requireNamespace("terra", quietly = TRUE)) {
        stop("Please install terra package")
      }
      terraSrcs <- Filenames(object)
      if (any(nchar(terraSrcs) > 0)) {
        out <- lapply(terraSrcs, function(x) {
          if (grepl("^NETCDF:", x)) {
            x <- sub("^NETCDF:\"", "", x)
            x <- sub("\":.*$", "", x)
          }
          .robustDigest(object = asPath(x), length = length, algo = algo, quick = quick)
        })

        dig <- .robustDigest(
          list(
            terra::nrow(object), terra::ncol(object), terra::nlyr(object),
            terra::res(object), terra::crs(object),
            as.vector(terra::ext(object)), # There is something weird with this pointer that doesn't cache consistently
            names(object)
          ),
          length = length, quick = quick,
          algo = algo, classOptions = classOptions
        ) # don't include object@data -- these are volatile
        ## which band of which file each layer reads, unless the layers are every band of each
        ## file in order (then nothing is added, so those digests are unchanged)
        layerBands <- .spatRasterLayerBands(object)
        forDig <- if (is.null(layerBands)) list(out, dig) else list(out, dig, layerBands)
      } else {
        warns <- withCallingHandlers(forDig <- terra::wrap(object),
                                     warning = function(w) {
                                       if (isTRUE(any(grepl("raster has no values", w[[1]]))))
                                         invokeRestart("muffleWarning")
                                     })
      }
    } else if (.isSpatVector(object)) {
      if (!requireNamespace("terra", quietly = TRUE)) {
        stop("Please install terra package")
      }
      # Digest version >= 4: platform-stable digest. Earlier versions keep the
      # `wrapSpatVector` path, so existing caches are not invalidated by default.
      forDig <- if (.digestVersion() >= 4L) {
        digestSpatVector(object)
      } else {
        wrapSpatVector(object)
      }
    } else if (.isSF(object) && .digestVersion() >= 4L) {
      # Digest version >= 4 only: route `sf` through the same platform-stable
      # algorithm as `SpatVector`. At earlier versions (the default), `sf` falls
      # through to the generic path below, unchanged, so caches are unaffected.
      if (!requireNamespace("terra", quietly = TRUE)) {
        stop("Please install terra package")
      }
      forDig <- digestSpatVector(terra::vect(object))
    } else if (inherits(object, "SpatExtent")) {
      forDig <- .wrap(object)
    } else if (inherits(object, "drive_id")) {
      if (.requireNamespace("googledrive")) {
        forDig <- try(.gdriveRetry(googledrive::drive_get(object)))
        if (inherits(forDig, "try-error")) {
          message("Detected that object is a googledrive id; can't access it online; ",
                  "evaluating only the url as character string")
          forDig <- object
        }
      }
    } else {
      forDig <- .removeCacheAtts(object)
    }
    out <- .doDigest(forDig, algo)
    return(out)
  }
)

# Which band of which source file each layer of a file-backed SpatRaster reads, as
# list(source = <index of the layer's file among the files, in order of first use>,
# band = <band in that file>), or NULL when the layers are every band of each file, in order.
# The files' contents, the dimensions and the layer names are digested already, but not this:
# two subsets of one file (terra::subset(r, c(1, 1, 2)) and terra::subset(r, c(2, 2, 1)))
# given the same names digested the same, so a cached call returned one's result for the
# other. NULL keeps the digest of an ordinary (whole-file) raster as it was, so existing
# cache entries stay valid. A file terra cannot open counts as not whole.
.spatRasterLayerBands <- function(object) {
  sb <- tryCatch(terra::sources(object, bands = TRUE), error = function(e) NULL)
  if (is.null(sb)) return(NULL) # a terra without `bands =`: digest as before
  src <- as.character(sb$source)
  files <- unique(src[nzchar(src)])
  if (!length(files)) return(NULL)
  whole <- tryCatch({
    full <- terra::sources(terra::rast(files), bands = TRUE)
    identical(src, as.character(full$source)) &&
      identical(as.integer(sb$bands), as.integer(full$bands))
  }, error = function(e) FALSE)
  if (whole) return(NULL)
  list(source = match(src, files), band = as.integer(sb$bands))
}

# Platform-stable digest representation of a SpatVector. Used by .robustDigest()
# when the digest version (.digestVersion()) is >= 4. The previous
# representation (wrapSpatVector()) could digest the same vector to different
# values on different operating systems, which broke shared/cloud caching of
# sf/SpatVector objects across machines. This representation is built to be
# identical across platforms:
#  * geometry is taken as the numeric vertex matrix terra::geom(x) (columns
#    geom, part, x, y, hole), and the x/y coordinates are rounded to `precision`
#    digits. Rounding the numbers directly (no float-to-string conversion) is
#    both platform-stable and ~7x faster than rounding numbers inside WKT
#    strings. terra::geomtype(x) is included so geometries with identical
#    vertices but a different type (e.g. a polygon vs a line) do not collide;
#  * the attribute table is column-sorted (and row-sorted when it has rows), so
#    incidental column/row ordering does not change the result.
digestSpatVector <- function(x, precision = 6) {
  geom <- terra::geom(x)
  geom[, c("x", "y")] <- round(geom[, c("x", "y")], precision)
  # Attribute table, made platform-stable:
  #  * columns are ordered by name with the locale-independent radix method;
  #  * rows are LEFT in feature order (not sorted) so they stay aligned with the
  #    geometry matrix above. Sorting rows independently (the earlier approach)
  #    is unsafe on two counts: it depends on the locale (LC_COLLATE orders
  #    accented text differently across OSes -> different digest), and it
  #    decouples each feature's attributes from its geometry (swapping which
  #    feature carries which attributes would not change the digest -- a hash
  #    collision);
  #  * character/factor text (and column names) is coerced to UTF-8 as cheap
  #    insurance. terra already returns UTF-8 for stored attributes, so this is
  #    usually a no-op, but it guarantees the mark regardless of how the
  #    SpatVector was built.
  attrs <- as.data.frame(x)
  if (NCOL(attrs) > 0L) {
    attrs[] <- lapply(attrs, function(col) {
      if (is.factor(col)) `levels<-`(col, enc2utf8(levels(col)))
      else if (is.character(col)) enc2utf8(col)
      else col
    })
    names(attrs) <- enc2utf8(names(attrs))
    attrs <- attrs[, order(names(attrs), method = "radix"), drop = FALSE]
  }
  list(geom = geom, type = terra::geomtype(x), attrs = attrs)
}

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "function",
  definition = function(object, .objects, length, algo, quick, classOptions) {
    .robustDigestFormatOnly(object, algo = algo)
  }
)

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "expression",
  definition = function(object, .objects, length, algo, quick, classOptions) {
    .robustDigestFormatOnly(object, algo = algo)
  }
)

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "language",
  definition = function(object, .objects, length, algo, quick, classOptions) {
    .robustDigestFormatOnly(object, algo = algo)
  }
)

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "call",
  definition = function(object, .objects, length, algo, quick, classOptions) {
    .robustDigestFormatOnly(object, algo = algo)
  }
)

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "character",
  definition = function(object, .objects, length, algo, quick, classOptions) {
    object <- .removeCacheAtts(object)

    # Realize a deferred-string ALTREP so it digests identically to its
    # materialized form. A "deferred string" (e.g. produced by rbind of many
    # data.frames, as.character of a factor, etc.) serializes differently from a
    # plain STRSXP -- and differently across R versions/platforms -- so the same
    # character content can yield different cacheIds on, say, Linux vs Windows.
    # `object[]` realizes it; it is a no-op for an already-materialized vector
    # (identical content/serialization, names preserved), so existing cacheIds are
    # unchanged for non-ALTREP data. Gated to the platform-stable digest version,
    # consistent with the sf/SpatVector treatment.
    if (.digestVersion() >= 4L) object <- object[]

    simpleDigest <- TRUE # default -- only as character vector
    if (inherits(object, "fs_path")) {
      return(.robustDigest(asPath(object)))
    }
    if (getOption("reproducible.testCharacterAsFile", FALSE)) {
      if (!quick) {
        # If a character string has nonASCII characters e.g., from french
        #  "Cordill\xe8re arctique", file.exists fails with "file name conversion problem" error
        howMany <- min(10, NROW(object))
        whCheck <- object[1:howMany]
        asc <- iconv(whCheck, "latin1", "ASCII")
        if (anyNA(asc)) {
          whCheck <- whCheck[!is.na(asc)]
        }

        if (any(unlist(lapply(whCheck, file.exists)))) { # only try first 10 elements
          simpleDigest <- FALSE
        }
      }
    }
    if (!simpleDigest) { # Old behaviour -- digest as file
      # object <- asPath(object)
      unlist(lapply(object, function(x) {
        if (dir.exists(x)) {
          .doDigest(basename(x), algo)
        } else if (file.exists(x)) {
          digest(file = x, length = length, algo = algo)
        } else {
          .doDigest(x, algo)
        }
      }))
    } else {
      .doDigest(object, algo = algo)
    }
  }
)

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "Path",
  definition = function(object, .objects, length, algo, quick, classOptions) {
    nParentDirs <- attr(object, "nParentDirs")
    object <- .removeCacheAtts(object)

    if (!quick) {
      lapply(object, function(x) {
        isExistentFile <- FALSE
        if (file.exists(x)) {
          if (!dir.exists(x)) {
            isExistentFile <- TRUE
          }
        }
        if (isExistentFile) {
          digest::digest(file = x, length = length, algo = algo)
        } else {
          # just do file basename as a character string, if file does not exist
          .doDigest(basenames3(x, nParentDirs), algo = algo)
        }
      })
    } else {
      .doDigest(basenames3(object, nParentDirs), algo = algo)
    }
  }
)

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "environment",
  definition = function(object, .objects, length, algo, quick, classOptions) {
    object <- .removeCacheAtts(object)
    if (is.null(classOptions[["prevEnvir"]])) {
      classOptions[["prevEnvir"]] <- list()
      doneAlready <- list(FALSE)
    } else {
      doneAlready <- lapply(classOptions[["prevEnvir"]], function(pe) identical(pe, object))
    }
    classOptions[["prevEnvir"]] <- unique(append(classOptions[["prevEnvir"]], object))

    if (!any(unlist(doneAlready))) {
      asList <- as.list(object, all.names = TRUE)
      da <- which(unlist(doneAlready))
      if (length(da)) {
        asList <- asList[-da]
      }
      rd <- .robustDigest(asList,
                          .objects = .objects,
                          length = length,
                          algo = algo, quick = quick, classOptions = classOptions
      )
    } else {
      rd <- NULL
    }
    return(rd)
  }
)

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "list",
  definition = function(object, .objects, length, algo, quick, classOptions) {
    object <- .removeCacheAtts(object)
    object <- rmDotObjects(object, .objects)
    .objects <- dotObjectsToNULL(object, .objects) # only use it once

    # if (!is.null(.objects)) {
    #   # This will get "only the top=level" list ... if it matches
    #   correctList <- intersect(.objects, names(object))
    #   if (length(correctList) > 0) {
    #     object <- object[.objects]
    #     .objects <<- NULL
    #   }
    # }

    objsSorted <- .sortDotsUnderscoreFirst(object)
    # addr <- list()
    # seen <- new.env(parent = emptyenv())
    # localAddrs <- Map(o = objsSorted, function(o) lobstr::obj_addr(o))

    inner <- Map(x = objsSorted, i = seq_along(objsSorted), # addr = localAddrs,
                 function(x, i) {#, addr) {

                   if (!is.null(attr(x, ".Cache")$newCache)) {
                     x <- .setSubAttrInList(x, ".Cache", "newCache", NULL)
                     if (!identical(attr(x, ".Cache")$newCache, NULL)) stop("attributes are not correct 1")
                   }

                   # if (exists(addr, envir = seen)) {
                   #   return(seen[[addr]])
                   # }

                   withCallingHandlers({

                     result <- .robustDigest(
                       object = x, .objects = .objects,
                       length = length,
                       algo = algo, quick = quick, classOptions = classOptions
                     )
                   }, error = function(e) {
                     nam <- names(objsSorted)
                     if (!is.null(nam)) {
                       messageCache("Error occurred during .robustDigest of ", nam[i])
                     }
                   })
                   # seen[[addr]] <- result

                   result

    })
    ## have to distinguish a list from an object not in a list
    # append(list(._list = .doDigest(inner)), inner)
    inner
  }
)

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "data.frame",
  definition = function(object, .objects, length, algo, quick, classOptions) {
    #  Need a specific method for data.frame or else it get "list" method, which is wrong
    object <- .removeCacheAtts(object)
    dig <- lapply(object, .robustDigest, algo = algo, quick = quick, classOptions = classOptions)

    # # This is forcing `quick` TRUE because if a column is a character of file names,
    # #   it will evaluate every file; a user should specify with asPath()
    # Paths <- vapply(object, is, "Path", FUN.VALUE = logical(1))
    # dig <- character(length(object))
    # whNotPaths <- which(!Paths)
    # whPaths <- which(Paths)
    # # Can't use whNotPaths because data.table wouyld need ..whNotPaths ... so calculate it in the data.table
    # cn <- colnames(object)
    # cnNotPaths <- cn[whNotPaths]
    # cnPaths <- cn[whPaths]
    # if (any(!Paths)) {
    #   if (is.data.table(object))
    #     dig[whNotPaths] <- lapply(object[, ..cnNotPaths], .robustDigest, algo = algo, quick = TRUE, classOptions = classOptions)
    #   else
    #     dig[whNotPaths] <- lapply(object[, cnNotPaths], .robustDigest, algo = algo, quick = TRUE, classOptions = classOptions)
    # }
    # if (any(Paths)) {
    #   if (is.data.table(object))
    #     dig[whPaths] <- lapply(object[, ..cnPaths], .robustDigest, algo = algo, quick = TRUE, classOptions = classOptions)
    #   else
    #     dig[whPaths] <- lapply(object[, cnPaths], .robustDigest, algo = algo, quick = TRUE, classOptions = classOptions)
    # }
    .robustDigest(unlist(dig), quick = TRUE, algo = algo, classOptions = classOptions)
  }
)

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "numeric",
  definition = function(object, .objects, length, algo, quick, classOptions) {
    #  Need a specific method for data.frame or else it get "list" method, which is wrong
    object <- .removeCacheAtts(object)
    # From ad hoc tests, 6 was the highest I could go to maintain consistent between Linux and Windows
    .doDigest(round(object, getOption("reproducible.digestDigits", 7)), algo = algo)
  }
)

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "matrix",
  definition = function(object, .objects, length, algo, quick, classOptions) {
    #  Need a specific method for data.frame or else it get "list" method, which is wrong
    object <- .removeCacheAtts(object)
    dims <- dim(object)
    dim(object) <- NULL # need to get the separate numeric or integer, i.e., there is rounding
    out <- .robustDigest(list(dims, object), classOptions = classOptions, algo = algo)
    .doDigest(out, algo = algo)
    # From ad hoc tests, 6 was the highest I could go to maintain consistent between Linux and Windows
  }
)

#' @rdname robustDigest
#' @export
setMethod(
  ".robustDigest",
  signature = "integer",
  definition = function(object, .objects, length, algo, quick, classOptions,
                        cacheSaveFormat = getOption("reproducible.cacheSaveFormat")) {
    #  Need a specific method for data.frame or else it get "list" method, which is wrong
    object <- .removeCacheAtts(object)
    if (identical(cacheSaveFormat, .qs2Format) &&
        identical(getOption("reproducible.cacheSpeed"), "fast")) {
      os <- objSize(object)
      if (os == 680) {
        # Means it is ALTREP --> convert to non-ALTREP for qs only
        if (!is.factor(object))
          object <- as.integer(object + 0.0)
      }
      # qs doesn't save ALTREP yet for numerics

    }
    # From ad hoc tests, 7 was the highest I could go to maintain consistent between Linux and Windows
    .doDigest(object, algo = algo)
  }
)


basenames3 <- function(object, nParentDirs) {
  if (missing(nParentDirs)) {
    nParentDirs <- 0
  }
  object <- if (nParentDirs > 0) {
    obj <- object
    objOut <- basename(obj)
    for (i in seq_len(nParentDirs)) {
      obj <- dirname(obj)
      objOut <- file.path(basename(obj), objOut)
    }
    objOut
  } else {
    basename(object)
  }
  object
}

#' Remove attributes that are highly varying
#'
#' @param x Any arbitrary R object that could have attributes
.removeCacheAtts <- function(x) {
  if (!is.null(attr(x, "tags"))) {
    attr(x, "tags") <- NULL
  }
  if (!is.null(attr(x, ".Cache"))) {
    attr(x, ".Cache") <- NULL
  }
  if (!is.null(attr(x, callInCache))) {
    attr(x, callInCache) <- NULL
  }
  if (!is.null(attr(x, cacheChainingOuterFunctionName))) {
    attr(x, cacheChainingOuterFunctionName) <- NULL
  }

  x
}

.robustDigestFormatOnly <- function(object, .objects, length, algo, quick,
                                    classOptions) {
  object <- .removeCacheAtts(object)
  if (is.call(object)) object <- .digestEmbeddedS4(object, algo = algo)
  .doDigest(format(object), algo = algo)
}

# A call can hold evaluated objects, e.g. the values Cache() puts in place of names in an
# unevaluated pipe. format() prints an S4 object such as a terra SpatVector as
# `new("SpatVector", pntr = new("Rcpp_SpatVector", .xData = <environment>))`, the same for
# every object, so calls using different ones got the same digest. Replace each S4 object
# (not functions: a generic such as terra::aggregate is S4) by its own .robustDigest; calls
# without one format exactly as before, so their digests do not change.
.digestEmbeddedS4 <- function(x, algo) {
  for (i in seq_along(x)) {
    if (identical(x[[i]], quote(expr = ))) next # an empty argument, as in x[, 1]
    el <- x[[i]]
    if (is.call(el)) {
      x[[i]] <- .digestEmbeddedS4(el, algo = algo)
    } else if (isS4(el) && !is.function(el)) {
      x[[i]] <- paste(.robustDigest(el, algo = algo), collapse = "")
    }
  }
  x
}

.doDigest <- function(x, algo, length = Inf, file,
                      newAlgo = NULL,
                      cacheSpeed = getOption("reproducible.cacheSpeed", "slow"), ...) {
  # the ... is just a passthrough so this function doesn't fail if there are other args
  if (missing(algo)) algo <- formals(.robustDigest)$algo

  out <- if (!missing(file)) {
    digest::digest(file = x, algo = algo, length = length)
  } else {
    if (cacheSpeed == "fast") {
      cacheSpeed <- 2L
    } else if (cacheSpeed == "slow") {
      cacheSpeed <- 1L
    }
    if (cacheSpeed == 1) {
      if (length(x) == 1) {
        if (is.atomic(x))
          if (isTRUE(is.na(x)))
            x <- NA # make all NAs (NA_real_, NA, NA_character_ equal
      }
    } else if (cacheSpeed == 2) {
      algo <- "spooky"
    } else {
      stop("options('reproducible.cacheSpeed') must be 1, 2, 'slow' or 'fast'")
    }
    out <- digest::digest(x, algo = algo)
  }
  out
}

rmDotObjects <- function(object, .objects) {
  if (!is.null(.objects)) {
    # This will get "only the top=level" list ... if it matches
    correctList <- intersect(.objects, names(object))
    if (length(correctList) > 0) {
      object <- object[.objects]
      attr(object, ".objects") <- .returnNothing
    }
  }
  object
}


dotObjectsToNULL <- function(object, .objects) {
  if (identical(attr(object, ".objects"), .returnNothing))
    .objects <- NULL # only use it once
  .objects
}



# CacheAddressEnv <- function(envir = .GlobalEnv, create = FALSE, remove = FALSE) {
#   browser()
#   env <- NULL
#   cae <- "CacheAddressEnv"
#   if (isTRUE(remove)) {
#     rm(list = cae, envir = .pkgEnv)
#   } else {
#     if (exists(cae, envir = .pkgEnv)) {
#       env <- get(cae, envir = .pkgEnv, inherits = FALSE)
#     }
#     if (create %in% TRUE) {
#       obj <- paste0(".reproducibleCacheAddressEnv")
#       if (!exists(obj, envir = envir))
#         assign(obj, new.env(parent = emptyenv()), envir = envir)
#
#       if (is.null(.pkgEnv[[cae]]))
#         assign(cae, new.env(parent = emptyenv()), envir = .pkgEnv)
#
#       assign(obj, envir[[obj]], envir = .pkgEnv[[cae]])# <- env
#     }
#
#     if (exists(obj, envir = envir) && is.null(env)) {
#       env <- get(obj, envir = envir, inherits = FALSE)
#     }
#
#   }
#   env
# }
#
# reproducible.CacheAddressEnv <- "reproducible.CacheAddressEnv"
#
# memoiseEnv <- function(cachePath, envir = .GlobalEnv) {
#   memPersist <- isTRUE(getOption("reproducible.memoisePersist", NULL))
#   if (memPersist) {
#     obj <- paste0(".reproducibleMemoise_", cachePath)
#     if (!exists(obj, envir = envir))
#       assign(obj, new.env(parent = emptyenv()), envir = envir)
#     memEnv <- get(obj, envir = envir, inherits = FALSE)
#   } else {
#     if (is.null(.pkgEnv[[cachePath]])) {
#       .pkgEnv[[cachePath]] <- new.env(parent = emptyenv())
#     }
#     memEnv <- .pkgEnv[[cachePath]]
#   }
#   memEnv
# }
