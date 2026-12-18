## non-exported attribute stuff -------------------------------------------------
attributesReassign <- function(atts, obj) {
  ## not setdiff(): attribute names are unique already, so its unique() is dead
  ## weight, and its as.vector() coercion path dominates when this is called
  ## once per object while unwrapping. ~14x faster, same result. This is 44% of
  ## SpaDES.core::loadSimList(parse = FALSE) on a large simList.
  nms <- names(atts)
  attsNames <- nms[!nms %in% knownAtts]
  if (length(attsNames))
    for (att in attsNames) {
      if (is.null(attr(obj, att))) {
        attr(obj, att) <- atts[[att]]
      }
    }
  obj
}

knownAtts <- c("cpp", "class", "attributes", "values", "definition", "pnt", "ptr", "pntr")

## non-exported tag stuff -------------------------------------------------------

parseTags <- function(tags) {
  out <- strsplit(tags, ":")
  tags2 <- lapply(out, function(x) x[[1]])
  tags1 <- as.data.table(do.call(rbind, tags2))
  vals <- vapply(seq_len(NROW(tags1)), function(i) {
    gsub(paste0(tags1[[1]][i], ":"), "", tags[i])
  }, FUN.VALUE = character(1))
  set(tags1, NULL, "tagValue", vals)
  setnames(tags1, "V1", "tagKey")
  tags1
}

tagFilesToLoad <- "filesToLoad"
tagRelToWhere <- "relToWhere"
tagOrigFilename <- "origFilename"
tagOrigRelName <- "origRelName"
tagFilenamesInCache <- "filenamesInCache"

tagsSpatRaster <- function(obj = NULL, relToWhere = NULL, relName = NULL, cls = NULL,
                           whLayers = NULL, layerNams = NULL, obj2 = NULL,
                           filenamesInCache = NULL, cacheId = NULL) {
  fe <- if (is.null(obj)) NULL else tools::file_ext(obj)
  if (is.null(cacheId)) cacheId <- NULL
  c(
    attr(obj, "tags"),
    paste0(tagRelToWhere, ":", names(relToWhere)),
    paste0(tagOrigFilename, ":", basename2(obj)),
    paste0(tagOrigRelName, ":", relName),
    paste0("fromDisk:", TRUE),
    paste0("class:", cls),
    paste0("fileFormat:", fe),
    paste0("saveRawFile:", TRUE),
    paste0("loadFun:", "terra::rast"),
    paste0("whLayers:", whLayers),
    paste0("layerNames:", layerNams),
    paste0(tagFilesToLoad, ":", basename2(obj2)),
    paste0(tagFilenamesInCache, ":", filenamesInCache),
    paste0("cacheId:", cacheId)
  )
}

## non-exported path functions --------------------------------------------------

absoluteBase <- function(relToWhere, cachePath = getOption("reproducible.cachePath"), ...) {
  if (identical(relToWhere, "cachePath") && !is.null(cachePath)) {
    ab <- cachePath
  } else if (identical(relToWhere, "getwd")) {
    ab <- getwd()
  } else {
    possRelPaths <- modifyListPaths(cachePath, ...)
    if (relToWhere %in% names(possRelPaths)) {
      ab <- try(possRelPaths[[relToWhere]])
    } else {
      ab <- try(possRelPaths[[1]])
    }
    if (is(ab, "try-error")) {
      stop("Could not resolve a relative path from cachePath = ", cachePath,
           " (relToWhere = ", relToWhere, "): ", attr(ab, "condition")$message)
    }
  }

  ab
}

#' @importFrom utils modifyList
modifyListPaths <- function(cachePath = getOption("reproducible.cachePath"), ...) {
  possRelPaths <- list()
  if (!missing(cachePath) && !is.null(cachePath))
    possRelPaths$cachePath <- cachePath
  dots <- list(...)
  if (length(dots)) {
    if (is(dots[[1]], "list")) {
      if (is.null(names(dots[[1]])))
        stop("wrapSpatRaster and unwrapSpatRaster require named list passed to dots")
      possRelPaths <- modifyList(dots[[1]], possRelPaths)
    }
  }
  # Semantic, machine-independent project anchors (e.g. SpaDES `paths(sim)`).
  #   Read from the option so the *same* named anchors are available at both
  #   save (wrapSpatRaster -> relativeToWhat) and load (unwrapSpatRaster ->
  #   remapFilenames) without threading them through every call signature.
  #   This is what lets a file-backed object be stored relative to e.g.
  #   `inputPath` on one machine and restored under another machine's
  #   `inputPath`. `cachePath`/`getwd` remain fallback anchors.
  anchors <- getOption("reproducible.fileBackedAnchors", NULL)
  if (is.list(anchors) && length(anchors) && !is.null(names(anchors))) {
    anchors <- anchors[nzchar(names(anchors))]
    possRelPaths <- modifyList(possRelPaths, anchors)
  }
  possRelPaths <- append(possRelPaths, list(getwd = getwd()))
  # Drop NULL/NA/empty anchor directories so they can never match spuriously or
  #   leak an "NA" path segment into a rebuilt filename. An anchor may hold several
  #   directories (e.g. modulePath), so clean element-wise. NB: nzchar(NA) is TRUE,
  #   so NA must be removed explicitly.
  possRelPaths <- lapply(possRelPaths, function(x) {
    if (is.null(x)) return(x)
    x[!is.na(x) & nzchar(x)]
  })
  keep <- vapply(possRelPaths, function(x) length(x) > 0L, logical(1))
  possRelPaths[keep]
}

relativeToWhat <- function(file, cachePath = getOption("reproducible.cachePath"), ...) {
  possRelPaths <- modifyListPaths(cachePath, ...)

  # Flatten anchors to (name, dir) pairs: a single anchor (e.g. modulePath) may hold
  #   several directories. Prefer the most specific (longest) anchor dir, so a nested
  #   anchor (e.g. `inputPath`) wins over a parent that also contains the file (e.g. a
  #   `projectPath` or `getwd`); otherwise the file would be stored relative to the
  #   broadest anchor and lose the semantic location it actually lived in.
  flatNames <- rep(names(possRelPaths), lengths(possRelPaths))
  flatPaths <- as.character(fs::path_norm(unlist(possRelPaths, use.names = FALSE)))
  ord <- order(nchar(flatPaths), decreasing = TRUE)
  flatNames <- flatNames[ord]
  flatPaths <- flatPaths[ord]

  dirnameFile <- as.character(fs::path_norm(dirname(file)))
  relName <- character(length(file))
  whichAnchor <- character(length(file))
  for (i in seq_along(file)) {
    found <- FALSE
    for (j in seq_along(flatPaths)) {
      anchor <- flatPaths[[j]]
      # The file is *under* (or at) the anchor when their common ancestor is the
      #   anchor itself. (The previous test, `common == dirname(file)`, was inverted:
      #   it only matched when the anchor sat inside the file's own directory.)
      # NB: coerce path_common()'s fs_path to plain character so identical() compares
      #   values, not classes (flatPaths is plain character).
      if (identical(as.character(fs::path_common(c(dirnameFile[i], anchor))), anchor)) {
        relName[i] <- as.character(fs::path_rel(dirnameFile[i], start = anchor))
        whichAnchor[i] <- flatNames[[j]]
        found <- TRUE
        break
      }
    }
    if (!found) {
      # Orphan: the file lives under no known anchor. Record its absolute directory
      #   with an empty anchor name; remapFilenames() will make this self-contained
      #   under the receiver's cache rather than resurrecting a foreign absolute path.
      relName[i] <- dirnameFile[i]
      whichAnchor[i] <- ""
    }
  }
  names(relName) <- whichAnchor
  relName
}

## non-exported wrap functions --------------------------------------------------

## `cachePath` was the name of the first path argument of `.wrap()`/`.unwrap()` and their methods; it is
## also where file-backed objects are saved or found outside of `Cache()`, so it is now `filebackedPath`.
## Methods (also those in other packages) call this so that the old name keeps working, with a message.
#' @param filebackedPathMissing,cachePathMissing `missing()` of the two arguments in the calling method.
#' @export
#' @rdname dotWrap
.filebackedPath <- function(filebackedPath, filebackedPathMissing, cachePath, cachePathMissing) {
  if (cachePathMissing) return(filebackedPath)
  ## the old name is accepted silently for now: SpaDES.core and clusters still pass it, and a
  ## message there breaks their "no unexpected messages" tests. Add a deprecation message once
  ## they use filebackedPath (SpaDES.core#481, clusters#38).
  if (filebackedPathMissing) return(cachePath)
  filebackedPath
}

wrapSpatRaster <- function(obj, filebackedPath = getOption("reproducible.cachePath"), cacheId = NULL,
                           ..., copyFiles = FALSE) {
  fns <- Filenames(obj, allowMultiple = FALSE)

  cls <- class(obj)
  fnsMulti <- filenamesWithSidecars(obj)
  obj2 <- asPath(Filenames(obj, allowMultiple = FALSE))
  nlyrsInFile <- as.integer(terra::nlyr(terra::rast(fns)))
  layerNams <- paste(names(obj), collapse = layerNamesDelimiter)

  ## A file-backed raster can:
  ## 1) not be using all the layers in the file; and
  ## 2) have layer names renamed.
  whLayers <- seq_along(names(obj))
  if (!identical(nlyrsInFile, length(names(obj)))) {
    rr <- terra::rast(fns)
    ## One entry per layer of `obj`, in `obj`'s order: the index of the file layer with the same
    ## values. A file layer may serve several object layers (a stack sampled with replacement).
    ## File layers are digested at most once, and only as far as needed.
    fileDigs <- rep(NA_character_, nlyrsInFile)
    whLayers <- vapply(seq_len(terra::nlyr(obj)), function(i) {
      dig <- .robustDigest(obj[[i]][])
      for (ln in seq_len(nlyrsInFile)) {
        if (is.na(fileDigs[ln])) fileDigs[ln] <<- .robustDigest(rr[[ln]][])
        if (identical(fileDigs[ln], dig)) return(ln)
      }
      NA_integer_
    }, integer(1))
    if (anyNA(whLayers)) {
      stop("wrapSpatRaster: layer(s) ", paste(names(obj)[is.na(whLayers)], collapse = ", "),
           " of the object are not in its file ", fns[1])
    }
  }
  obj <- asPath(fnsMulti)

  relToWhere <- relativeToWhat(obj, filebackedPath, ...)
  # if ("" %in% names(relToWhere)) {
  #   # absBase <- browser()
  # }
  # absBase <- absoluteBase(names(relToWhere), filebackedPath, ...)
  relPath <- unname(unlist(relToWhere))
  relName <- file.path(relPath, basename2(obj))

  # Change the filename of the file-backing to include the cachdId as a prefix
  filenameInCache <- filenameInCacheWPrefix(obj, cacheId)
  if (isTRUE(copyFiles)) {
    ## same place and names that Cache() uses (see saveFilesInCacheFolder) and that unwrapSpatRaster reads from
    hardLinkOrCopy(fnsMulti, file.path(CacheStorageDir(filebackedPath), filenameInCache), verbose = -2)
  }
  # filenameInCache <- if (is.null(cacheId)) obj else .prefix(obj, prefixCacheId(cacheId))
  # filenameInCache <- basename2(filenameInCache)
  # if (!identical(filenameInCache, filenameInCache2)) browser()

  tags <- tagsSpatRaster(obj, relToWhere, relName, cls, whLayers, layerNams, obj2, filenameInCache,
                         cacheId)
  attr(obj, "tags") <- tags

  # c(
  #   attr(obj, "tags"),
  #   paste0(tagRelToWhere, ":", names(relToWhere)),
  #   paste0(tagOrigFilename, ":", basename2(obj)),
  #   paste0(tagOrigRelName, ":", relName),
  #   # paste0("origDirname:", dirname(obj)),
  #   paste0("fromDisk:", TRUE),
  #   paste0("class:", cls),
  #   paste0("fileFormat:", tools::file_ext(obj)),
  #   paste0("saveRawFile:", TRUE),
  #   paste0("loadFun:", "terra::rast"),
  #   paste0("whLayers:", whLayers),
  #   paste0("layerNames:", layerNams),
  #   paste0(tagFilesToLoad, ":", basename2(obj2))
  # )
  obj
}

unwrapSpatRaster <- function(obj, filebackedPath = getOption("reproducible.cachePath"), cacheId = NULL, ...) {
  fns <- Filenames(obj)
  if (isTRUE(any(nchar(fns) > 0))) {
    tags <- attr(obj, "tags")
    if (!is.null(tags)) {
      if (!is.null(filebackedPath)) {
        filenameInCache <- CacheStoredFile(filebackedPath,
                                           # cacheId = tools::file_path_sans_ext(basename(obj)),
                                           obj = obj, readOnly = TRUE
        )
        filenameInCache <- filenameInCacheWPrefix(filenameInCache, cacheId = cacheId, relative = FALSE)
        # Rebuild the destination from the stored *relative* tags (anchor + relName)
        #   rather than reusing `fns` (the producing machine's embedded absolute path).
        #   Passing `fns` as `obj` here short-circuited remapFilenames() to the verbatim
        #   producer path, which is what made a cloud-cached raster try to write back to
        #   e.g. /home/<producer>/... on a different user's machine.
        newFiles <- remapFilenames(tags = tags, cachePath = filebackedPath, cacheId = cacheId, ...)
        fromFiles <- unlist(filenameInCache)
      } else {
        newFiles <- remapFilenames(tags = tags, cachePath = filebackedPath, cacheId = cacheId, ...)
        fromFiles <- unlist(fns) # fnToLoad <- newFiles$newName
      }
      ## The destination is not cleared first (it used to be, which also broke remapFilenames();
      ## see the tests): a file that already holds this entry is left alone, so a second load in
      ## this or another process does not rewrite it, and a new file appears in one step.
      publishFile(fromFiles, newFiles$newName)
      # tags <- parseTags(tags)
      # origRelName <- extractFromCache(tags, tagOrigRelName)
      # origFilename <- extractFromCache(tags, tagOrigFilename) # tv[tk == tagOrigFilename]
      # relToWhere <- extractFromCache(tags, "relToWhere")
      # # possPaths <- modifyListPaths(filebackedPath, ...)
      # absBase <- absoluteBase(relToWhere, filebackedPath, ...)
      # newName <- file.path(absBase, origRelName)

      # if (FALSE) {
      #   isAbs <- isAbsolutePath(origRelName)
      #   if (any(isAbs) || is.null(filebackedPath)) { # means that it had a specific path, not just relative
      #     newName2 <- file.path(normPath(extractFromCache(tags, "origDirname")), origFilename)
      #   } else {
      #     newName2 <- file.path(filebackedPath, origRelName)
      #   }
      # }

      # if (!identical(newName, newName2)) browser()

      # whFiles <- newFiles$newName[match(basename(extractFromCache(tags, tagFilesToLoad)), origFilename)]

      # if (!is.null(filebackedPath)) {
      #   filenameInCache <- CacheStoredFile(filebackedPath,
      #                                      # cacheId = tools::file_path_sans_ext(basename(obj)),
      #                                      obj = obj
      #   )
      #   feObjs <- file.exists(obj)
      #   if (any(feObjs))
      #     unlink(obj[feObjs])
      #   fnToLoad <- fns
      #   hardLinkOrCopy(unlist(filenameInCache), fns, verbose = 0)
      # } else {
      #   fnToLoad <- newFiles$newName
      #   hardLinkOrCopy(unlist(fns), newFiles$newName, verbose = 0)
      # }

      obj <- eval(parse(text = extractFromCache(newFiles$tagsParsed, "loadFun")))(newFiles$whFiles)
      possNames <- strsplit(extractFromCache(newFiles$tagsParsed, "layerNames"), split = layerNamesDelimiter)[[1]]
      ## `whLayers` is the file layer behind each layer of the object, in the object's order;
      ## a layer may repeat (a stack sampled with replacement)
      whLayers <- as.integer(extractFromCache(newFiles$tagsParsed, "whLayers"))
      if (length(whLayers) && !identical(whLayers, seq_len(terra::nlyr(obj)))) {
        obj <- obj[[whLayers]]
      }

      # names can be wrong e.g., with "nextNumericName" ... habitatQuality_1 instead of habitatQuality.
      #  Should use the one without the `nextNumericName`
      names(obj) <- possNames
    }
  }
  obj
}

unwrapRaster <- function(obj, cachePath = getOption("reproducible.cachePath"), cacheId) {
  origFilenames <- if (is(obj, "Raster")) {
    Filenames(obj) # This is legacy piece which allows backwards compatible
  } else {
    obj$origRaster
  }

  filesExist <- file.exists(origFilenames)
  cacheFilenames <- Filenames(obj)
  filesExistInCache <- file.exists(cacheFilenames)
  if (any(!filesExistInCache)) {
    fileTails <- gsub("^.+(rasters.+)$", "\\1", cacheFilenames)
    correctFilenames <- file.path(cachePath, fileTails)
    filesExistInCache <- file.exists(correctFilenames)
    if (all(filesExistInCache)) {
      cacheFilenames <- correctFilenames
    } else {
      stop("File-backed raster files in the cache are corrupt for cacheId: ", cacheId)
    }
  }
  out <- hardLinkOrCopy(cacheFilenames[filesExistInCache],
                        origFilenames[filesExistInCache],
                        overwrite = TRUE
  )

  newOutput <- updateFilenameSlots(obj$cacheRaster,
                                   Filenames(obj, allowMultiple = FALSE),
                                   newFilenames = grep("\\.gri$", origFilenames, value = TRUE, invert = TRUE)
  )
  obj <- newOutput
  obj <- .setSubAttrInList(obj, ".Cache", "newCache", FALSE)
  obj
}

## misc non-exported stuff ------------------------------------------------------
grepStartsTwoDots <- "^\\.\\."

## exported generics and functions ----------------------------------------------

### .tagsByClass ----------------------------------------------------------------

#' Exported generics and methods
#'
#' There are a number of generics that are exported for other packages to use.
#' These are listed below. They are not intended for use by normal users; rather,
#' they are made available for package developers to build specific methods.
#'
#' @details
#' The methods should do as described below.
#'
#' `.tagsByClass` should return a character vector, with a single colon (":") dividing
#' two parts: the tag type and tag value, for the specific class.
#'
#' @return
#' `.tagsByClass` default method returns `NULL`.
#'
#'
#' @param object Any R object.
#'
#' @author Eliot McIntire
#' @export
#' @name ExportedMethods
#' @aliases .tagsByClass
#' @rdname exportedMethods
#' @examples
#' .tagsByClass(character())
#'
setGeneric(".tagsByClass", function(object) {
  standardGeneric(".tagsByClass")
})

#' @export
#' @rdname exportedMethods
setMethod(
  ".tagsByClass",
  signature = "ANY",
  definition = function(object) {
    NULL
  }
)

### .cacheMessage ---------------------------------------------------------------

#' @details
#' `.cacheMessage` should make a call to `message` that gives information about
#' the loaded cached object being returned.
#'
#' @return `.cacheMessage`: nothing; called for its messaging side effect, which,
#' by default, just edits the name of the function into a generic "loaded cached result"
#' message.
#'
#' @param object Any R object.
#' @param functionName A character string indicating the function name
#' @param fromMemoise Logical. If `TRUE`, the message will be about
#'        recovery from memoised copy
#' @inheritParams Cache
#'
#' @author Eliot McIntire
#' @export
#' @rdname exportedMethods
#' @examples
#' a <- 1
#' .cacheMessage(a, "mean")
#'
setGeneric(".cacheMessage", function(object, functionName,
                                     fromMemoise = getOption("reproducible.useMemoise", TRUE),
                                     verbose = getOption("reproducible.verbose", 1)) {
  standardGeneric(".cacheMessage")
})

#' @export
#' @rdname exportedMethods
setMethod(
  ".cacheMessage",
  signature = "ANY",
  definition = function(object, functionName, fromMemoise, verbose = getOption("reproducible.verbose", 1)) {
    postMess <- NULL
    whMessage <- .message$LoadedCacheResult()
    if (isTRUE(fromMemoise)) {
      whMessage <- .message$LoadedCacheResult(2)
    } else if (fromMemoise %in% FALSE) {
      if (isTRUE(getOption("reproducible.useMemoise")))
        postMess <- paste0(" ", .message$AddingToMemoised)
    }
    baseMess <- .message$LoadedCache(whMessage, .messageFunctionFn(functionName)) # ELIOT HERE
    if (!is.null(postMess))
      baseMess <- paste0(baseMess, postMess)
    messageCache(baseMess, verbose = verbose)
    return(invisible(whMessage))
  }
)

### .cacheMessageObjectToRetrieve -------------------------------------------------------------

#' @param fullCacheTableForObj The data.table entry from the Cache database for only
#' this `cacheId`, e.g., via `showCache()`.
#' @inheritParams Cache
#' @inheritParams .unwrap
#'
#' @details
#' `.objecxtToRetrieveMessage` is the messaging for recovering an object from Cache.
#'
#' @export
#' @rdname exportedMethods
.cacheMessageObjectToRetrieve <- function(functionName, fullCacheTableForObj, cachePath = getOption("reproducible.cachePath"), cacheId = NULL,
                                          cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                                          verbose) {
  objSize <- as.numeric(tail(extractFromCache(fullCacheTableForObj, elem = "file.size"), 1))
  class(objSize) <- "object_size"
  bigFile <- isTRUE(objSize > 1e6)

  ## the entry's own file; a `fileFormat` tag is that of a file-backed object inside it (e.g. a .tif)
  messageCache(.message$ObjToRetrieveFn(functionName), ", ",
               #             messageCache("...(Object to retrieve (fn: ", .messageFunctionFn(functionName), ", ",
               paste(basename2(CacheStoredFile(cachePath, cacheId, cacheSaveFormat = cacheSaveFormat,
                                               readOnly = TRUE)), collapse = ", "),
               ")",
               if (bigFile) " is large: ",
               if (bigFile) format(objSize, units = "auto"),
               " ... ",
               verbose = verbose
  )
}

#' @details
#' `.addTagsToOutput` should add one or more attributes to an object, named either
#' `"tags"`, `"call"` or `"function"`. It may be wise to do a "deep" copy within this
#' method, but it may not be necessary.
#'
#' @inheritParams Cache
#'
#' @param object Any R object.
#'
#' @param FUN A function
#'
#' @param preDigestByClass A list, usually from `.preDigestByClass`
#'
#' @return `.addTagsToOutput`: The inputted object but with tags attached.
#'
#' @author Eliot McIntire
#' @export
#' @rdname exportedMethods
#'
setGeneric(".addTagsToOutput", function(object, outputObjects, FUN, preDigestByClass) { # nolint
  standardGeneric(".addTagsToOutput")
})

#' @export
#' @rdname exportedMethods
setMethod(
  ".addTagsToOutput",
  signature = "ANY",
  definition = function(object, outputObjects, FUN, preDigestByClass) { # nolint
    object
  }
)


### .preDigestByClass ---------------------------------------------------------------------------

#' `preDigestByClass`: A function called to do any miscellaneous things to
#' do before `.robustDigest` and after `FUN` call
#'
#' @param object Any R object.
#'
#' @return `.preDigestByClass`: A list with elements that have a difficult time
#'   being digested correctly, e.g., an S4 object with some elements removed and
#'   handled for digesting purposes. The default method for `preDigestByClass` and
#'   simply returns `NULL`.
#'
#' @author Eliot McIntire
#' @export
#' @rdname exportedMethods
#' @examples
#' a <- 1
#' .preDigestByClass(a) # returns NULL in the simple case here.
#'
setGeneric(".preDigestByClass", function(object) { # nolint
  standardGeneric(".preDigestByClass")
})

#' @export
#' @rdname exportedMethods
setMethod(
  ".preDigestByClass",
  signature = "ANY",
  definition = function(object) { # nolint
    NULL
  }
)

### .checkCacheRepo ---------------------------------------------------------------------------

#' `.checkCacheRepo`: normally, `checkPath` can be called directly, and if more
#' friendly, but that does not have class-specific methods.
#'
#' @param object An R object
#' @param create Logical. If TRUE, then it will create the path for cache.
#' @inheritParams Cache
#'
#' @return `.checkCacheRepo`: A character string with a path to a cache repository.
#'
#' @author Eliot McIntire
#' @export
#' @rdname exportedMethods
#' @examples
#' a <- normalizePath(file.path(tempdir(), "test"), mustWork = FALSE)
#' .checkCacheRepo(a, create = TRUE)
#'
setGeneric(".checkCacheRepo", function(object, create = FALSE,
                                       verbose = getOption("reproducible.verbose", 1)) {
  standardGeneric(".checkCacheRepo")
})

#' @export
#' @rdname exportedMethods
#' @include messages.R
setMethod(
  ".checkCacheRepo",
  signature = "ANY",
  definition = function(object, create, verbose = getOption("reproducible.verbose", 1)) {
    cachePath <- tryCatch(checkPath(object, create), error = function(x) {
      cachePath <- if (isTRUE(nzchar(getOption("reproducible.cachePath")[1]))) {
        tmpDir <- .reproducibleTempCacheDir()
        # Test whether the user has accepted the default. If yes, then give message.
        #  If no, then user is aware and doesn't need a message
        if (any(grepl(normPath(tmpDir), normPath(getOption("reproducible.cachePath")))) ||
            any(grepl(normPath(tempdir()), normPath(getOption("reproducible.cachePath"))))) {
          messageCache(.message$NoCachePathSupplied, " and getOption('reproducible.cachePath') is inside a temporary directory;\n",
                       "  this will not persist across R sessions.",
                       verbose = verbose
          )
        }
        getOption("reproducible.cachePath", tmpDir)
      } else {
        # No cachePath supplied AND the option is unset (the load-time default
        # is now NULL -- see reproducibleOptions()). Resolve to a session-temp
        # default and persist it into the option so subsequent calls in this
        # session see the same path. This is the "lazy first-use" hook that
        # replaces setting the option in .onLoad().
        cachePath <- .reproducibleTempCacheDir()
        messageCache(.message$NoCachePathSupplied, ". Using ", cachePath, verbose = verbose)
        options(reproducible.cachePath = cachePath)
        cachePath
      }
      checkPath(path = cachePath, create = create)
    })
  }
)

### .prepareOutput ----------------------------------------------------------------------------

#'  @details
#'  `.prepareOutput` allows a package developer to do whatever is needed to prepare
#'  the output on recovery from the cache repository. In other words,
#'  there are cases where the object being cached may have some modifications for
#'  writing to file/database that are not part of the object when returned in
#'  R. Example is a `NULL` entry. A class may need this to be stored on disk,
#'  but `NULL` does not store reliably on disk. So this would convert the
#'  `"NULL"` (character string, stored on disk) to a `NULL` returned to user.
#'  @inheritParams Cache
#'
#' @param object Any R object
#'
#' @return `.prepareOutput`: The object, modified
#'
#' @author Eliot McIntire
#' @export
#' @rdname exportedMethods
#' @examples
#' a <- 1
#' .prepareOutput(a) # does nothing
#'
#' b <- "NULL"
#' .prepareOutput(b) # converts to NULL
#'
#' if (requireNamespace("terra", quietly = TRUE)) {
#'   r <- terra::rast(terra::ext(0, 10, 0, 10), vals = 1:100)
#'
#'   # write to disk manually -- will be in tempdir()
#'   r <- terra::writeRaster(r, filename = tempfile(fileext = ".tif"))
#'
#'   # copy it to the cache repository
#'   r <- .prepareOutput(r, tempdir())
#' }
setGeneric(".prepareOutput", function(object, cachePath = getOption("reproducible.cachePath"), ...) {
  standardGeneric(".prepareOutput")
})

#' @export
#' @rdname exportedMethods
setMethod(
  ".prepareOutput",
  signature = "ANY",
  definition = function(object, cachePath = getOption("reproducible.cachePath"), ...) {
    if (is.character(object)) {
      if (length(object) == 1) {
        # need something to attach tags to if it is actually NULL
        if (identical(object, "NULL")) object <- NULL
      }
    }
    object
  }
)

### .addChangedAttr ---------------------------------------------------------------------------

#' @details
#' `.addChangedAttr` should return the same object, with this a very specific
#' attribute added: it must be named ".Cache", and have a sub-list element named
#' "changed", which must be a logical, `TRUE` or `FALSE`, to describe whether the object
#' has changed or not since last attempt to cache it. This is mostly useful when there
#' are only one or a few sub-elements of e.g., a large list, that are changed. `Cache`
#' will be able to only recover the changed parts, to reduce time required to
#' complete a call to `Cache`.
#'
#' @param object Any R object returned from a function
#' @param preDigest The full, element by element hash of the input arguments to that same function,
#' e.g., from `.robustDigest`
#' @param origArguments These are the actual arguments (i.e., the values, not the names) that
#'        were the source for `preDigest`
#' @param ... Anything passed to methods.
#'
#' @return `.addChangedAttr`: the object, with an attribute ".Cache" and sub-element, "changed",
#'   added set to either `TRUE` or `FALSE`
#'
#' @author Eliot McIntire
#' @export
#' @rdname exportedMethods
#' @examples
#' a <- 1
#' .addChangedAttr(a) # does nothing because default method is just a pass through
setGeneric(".addChangedAttr", function(object, preDigest, origArguments, ...) {
  standardGeneric(".addChangedAttr")
})

#' @export
#' @rdname exportedMethods
setMethod(
  ".addChangedAttr",
  signature = "ANY",
  definition = function(object, preDigest, origArguments, ...) {
    object
  }
)

#' Remap file names
#'
#' Update file path metadata for file-backed objects (e.g., `SpatRasters`).
#' Useful when moving saved objects between projects or machines.
#'
#' @param obj (optional) object whose file path metadata will be remapped
#' @param tags cache tags `data.table` object
#' @param cachePath character string specifying the path to the cache directory or `NULL`
#' @param cacheId (optional) the cache ID of the object. When given, a file whose original
#'   location cannot be restored is put in the cache as `<cacheId>_<filename>`, so files from
#'   different cached objects that share a file name do not overwrite each other.
#' @param ... Additional path arguments, passed to `absoluteBase()` and `modifyListPaths()`
#'
#' @export
#'
#' @examplesIf identical(Sys.getenv("NOT_CRAN"), "true")
#' # A file-backed object cached on one machine records where its files lived.
#' # remapFilenames() translates those to where they belong on THIS machine,
#' # using the anchors (e.g. inputPath) supplied in `paths`.
#' inputDir <- file.path(tempdir(), "remapExample")
#' dir.create(inputDir, showWarnings = FALSE)
#'
#' tags <- c(
#'   "origFilename:dem.tif",
#'   "origRelName:dem.tif",
#'   "relToWhere:inputPath", # the anchor the file was stored relative to
#'   "filesToLoad:/some/other/machine/inputs/dem.tif"
#' )
#'
#' newFiles <- remapFilenames(
#'   tags = tags, cachePath = NULL,
#'   paths = list(inputPath = inputDir)
#' )
#' newFiles$newName # now under THIS machine's inputPath
#'
#' unlink(inputDir, recursive = TRUE)
#' @importFrom fs path_join path_norm
remapFilenames <- function(obj, tags, cachePath = getOption("reproducible.cachePath"),
                           cacheId = NULL, ...) {
  tags <- parseTags(tags)
  origFilename <- extractFromCache(tags, tagOrigFilename) # tv[tk == tagOrigFilename]

  if (missing(obj)) {
    origRelName <- extractFromCache(tags, tagOrigRelName) |> fs::path_norm()
    relToWhere <- extractFromCache(tags, "relToWhere")

    ## NOTE: extractFromCache() is looking for specific tags which may not exist if saved
    ## using earlier versions of the package, and cannot be restored.
    if (is.null(relToWhere) || length(relToWhere) == 0) {
      stop("remapFileNames() cannot restore objects saved using a previous version of 'reproducible'.")
    }

    possRelPaths <- modifyListPaths(cachePath, ...)
    # relToWhere is per-file (the anchor name each file was stored relative to);
    #   recycle a scalar to match origRelName so we can resolve element-by-element.
    if (length(relToWhere) == 1L && length(origRelName) > 1L)
      relToWhere <- rep(relToWhere, length(origRelName))

    # Base for files whose anchor doesn't resolve / that are orphans. Prefer the
    #   cache (so a shared/cloud-cache entry becomes self-contained under the
    #   receiver's cache), but fall back to the first available anchor when there
    #   is no cache (cachePath = NULL) -- e.g. saveSimList()/loadSimList(), which
    #   anchor to projectPath/getwd, not a cache.
    haveCache <- !is.null(cachePath) && length(cachePath) && !is.na(cachePath[[1]]) &&
      nzchar(cachePath[[1]])
    fallbackBase <- if (isTRUE(haveCache)) cachePath[[1]]
      else if (length(possRelPaths)) possRelPaths[[1]][[1]] else getwd()

    newName <- vapply(seq_along(origRelName), function(i) {
      x <- origRelName[[i]]
      anchorNm <- if (length(relToWhere) >= i) relToWhere[[i]] else ""
      anchorResolves <- nzchar(anchorNm) && anchorNm %in% names(possRelPaths) &&
        !fs::is_absolute_path(x)
      # The anchor exists on this machine: restore the file to its original
      #   *relative* location under the receiver's own anchor (e.g. their inputPath).
      #   An anchor may map to several dirs (e.g. modulePath); use the first.
      #   Unless that lands in another process's temp dir (e.g. terraPath, which holds
      #   spat_<hash>_<producerPID>_<x>.tif): then treat it as an orphan, below.
      anchored <- if (isTRUE(anchorResolves))
        as.character(fs::path_norm(fs::path_join(c(absoluteBase(anchorNm, cachePath, ...)[[1]], x))))
      if (!is.null(anchored) && !.isForeignTempPath(anchored)) {
        anchored
      } else if (fs::is_absolute_path(x) && (file.exists(x) || file.exists(sidecarOwner(x))) &&
                 !.isForeignTempPath(x)) {
        # Genuinely present on this machine (same-machine save/load): keep as-is. A sidecar
        #   (`x.tif.aux.xml`) that was deleted goes back beside its file, not into the cache.
        x
      } else {
        # Anchor missing on this machine, or a foreign/orphan absolute path: make the
        #   object self-contained under THIS machine's cache. Never resurrect a path
        #   from the producing machine (the cause of the cross-user cloud-cache crash:
        #   "cannot create dir '/home/<producer>' ... Operation not supported").
        #   Keep the cacheId in that name. `basename(x)` alone is shared by every cached call
        #   whose raster happened to have that filename, so without the prefix they all land on
        #   one file in the cache root and silently overwrite one another -- matching the
        #   `<cacheId>_<name>` convention the save side already uses (filenameInCacheWPrefix()).
        rel <- x
        if (fs::is_absolute_path(rel)) {
          rel <- basename(rel)
          if (!is.null(cacheId) && length(cacheId) && nzchar(cacheId[[1]])) {
            rel <- paste0(cacheId[[1]], "_", rel)
          }
        }
        while (any(grepl(grepStartsTwoDots, rel))) {
          rel <- gsub(paste0(grepStartsTwoDots, "|(\\\\|/)"), "", rel)
        }
        as.character(fs::path_norm(fs::path_join(c(fallbackBase, rel))))
      }
    }, character(1))
  } else {
    newName <- obj
  }

  whFiles <- newName[match(basename(extractFromCache(tags, tagFilesToLoad)), origFilename)]
  list(newName = newName, whFiles = whFiles, tagsParsed = tags)
}

## An orphan path inside a temporary directory that belongs to some OTHER process -- terra's
## tempdir when it is not this session's tempdir() (a project pointing every worker at one
## scratch disk), or another R session's Rtmp* -- must not be resurrected on a cache hit even
## though the file still exists. The file there is named for the process that made it, which
## may be gone, so anything that clears that process's temp files (terra at its exit, a
## scratch sweeper) takes the live object with it: fireSense fits, 2026-09-12, "[project]
## cannot create dataset from source" on a rasterToMatch restored to a dead worker's
## /scratch/terra/spat_<hex>_<pid>_<x>.tif. This session's own tempdir() is left alone, so a
## same-session save/load keeps restoring to the original path.
.isForeignTempPath <- function(path) {
  under <- function(p, d) identical(as.character(fs::path_common(c(p, d))), d)
  ## Normalise the (existing) directory, not the file: normalizePath() leaves a path whose
  ## file does not exist yet unresolved, so /var/... vs /private/var/... (macOS) or 8.3 vs long
  ## names (Windows) would make a file under this session's own tempdir look foreign.
  normDir <- function(p) {
    d <- as.character(fs::path_norm(normPath(dirname(p))))
    ifelse(nzchar(basename(p)), file.path(d, basename(p)), d)
  }
  own <- as.character(fs::path_norm(normPath(tempdir())))
  terraTmp <- if (requireNamespace("terra", quietly = TRUE)) {
    as.character(fs::path_norm(normPath(terra::terraOptions(print = FALSE)$tempdir)))
  } else {
    character()
  }
  vapply(normDir(path), function(p) {
    if (under(p, own)) return(FALSE)
    if (length(terraTmp) && nzchar(terraTmp) && under(p, terraTmp)) return(TRUE)
    grepl("(^|/)Rtmp[A-Za-z0-9]+(/|$)", p)
  }, logical(1), USE.NAMES = FALSE)
}

#' @details
#' `updateFilenameSlots`: this exists because when copying file-backed rasters, the
#' usual mechanism of `writeRaster` can be very slow. This function allows
#' for a user to optionally create a hard link to the old file, give it a new
#' name, then update the filename slot(s) in the `Raster*` class object. This
#' can be 100s of times faster for large rasters.
#'
#' @return
#' `updateFilenameSlots`: The original object, but with its internal file pointer
#' updated to the `newFilenames`
#'
#' @export
#' @keywords internal
#' @param obj An object. This function only has useful methods for `Raster*`,
#'   with all other classes being simply a pass-through
#' @param curFilenames An optional character vector of filenames currently existing
#'   and that are pointed to in the obj. If omitted, will take from the `obj`
#'   using `Filenames(obj)`
#' @param newFilenames An optional character vector of filenames to use instead of
#'   the curFilenames. This can also be a single directory, in which case the
#'   renaming will be given:
#'   `file.path(newFilenames, basename(Filenames(obj, allowMultiple = FALSE)))`
#' @rdname exportedMethods
updateFilenameSlots <- function(obj, curFilenames, newFilenames, isStack = NULL) {
  UseMethod("updateFilenameSlots")
}

#' @rdname exportedMethods
#' @export
#' @keywords internal
updateFilenameSlots.default <- function(obj, curFilenames, newFilenames, isStack = NULL, ...) {
  if (inherits(obj, "Raster")) {
    if (missing(curFilenames)) {
      curFilenames <- Filenames(obj, allowMultiple = FALSE)
    }

    if (missing(newFilenames)) stop("newFilenames can't be missing: either new filenames or a single directory")
    # if newFilenames is a directory
    areDirs <- dir.exists(newFilenames)
    if (any(areDirs) && length(newFilenames) == 1) {
      newFilenames <- file.path(newFilenames, basename(curFilenames))
    }

    if (length(curFilenames) > 1) {
      for (i in seq_along(curFilenames)) {
        if (is.list(obj)) {
          slot(slot(obj[[i]], "file"), "name") <- newFilenames[i]
        } else {
          slot(slot(slot(obj, "layers")[[i]], "file"), "name") <- newFilenames[i]
        }
      }
    } else {
      if (is.null(isStack)) isStack <- is(obj, "RasterStack")
      if (!isStack) {
        slot(slot(obj, "file"), "name") <- newFilenames
      } else {
        if (length(newFilenames) == 1) {
          newFilenames <- rep(newFilenames, nlayers2(obj))
        }
        for (i in seq_len(nlayers2(obj))) {
          whFilename <- unique(match(
            withoutFinalNumeric(basename(newFilenames)),
            withoutFinalNumeric(basename(curFilenames))
          ))
          isNAwhFn <- is.na(whFilename)
          if (any(isNAwhFn)) {
            whFilename <- i
          }
          slot(slot(obj@layers[[i]], "file"), "name") <- newFilenames[whFilename]
        }
        # }
      }
    }
  }
  obj
}

#' @rdname exportedMethods
#' @export
#' @keywords internal
updateFilenameSlots.list <- function(obj, ...) {
  areRasters <- vapply(obj, is, "RasterLayer", FUN.VALUE = logical(1))
  if (all(areRasters)) {
    .requireNamespace("raster", stopOnFALSE = TRUE)
    # a separate option for list of RasterLayers because curFilename will be
    #   as long as all the filenames because there is a method for lists;
    #   passing this to updateFilaneSlots will fail if it is one RasterLayer
    #   at a time
    out <- updateFilenameSlots(raster::stack(obj), ...)
    out <- raster::unstack(out)
  } else {
    out <- lapply(obj, function(o) {
      updateFilenameSlots(o, ...)
    })
  }
  out
}

#' @rdname exportedMethods
#' @export
#' @keywords internal
updateFilenameSlots.environment <- function(obj, ...) {
  if (is.null(names(obj))) {
    names(obj) <- as.character(seq(obj))
  }
  lapply(obj, function(o) {
    updateFilenameSlots(as.list(o), ...)
  })
}

#' @details
#' `makeMemoiseable` and `unmakeMemoisable` methods are run during `Cache`. The
#' methods should address any parts that will not successfully work for memoising,
#' most notably, `data.table` or other pass-by-reference objects likely need to
#' be deep copied, so that the memoised version doesn't get changed after being
#' stashed in the RAM cache (i.e., memoised)
#'
#' @details
#' `makeMemoiseable` and `unmakeMemoisable` are, by default, just a pass through
#' for most class. `reproducible` only has a method for `data.table` class objects.
#'
#' @param x  An object to make memoisable.
#'           See individual methods in other packages.
#' @return The same object, but with any modifications, especially
#' dealing with saving of environments, which memoising doesn't handle
#' correctly in some cases.
#'
#' @export
#' @rdname exportedMethods
makeMemoisable <- function(x) {
  UseMethod("makeMemoisable")
}

#' @export
#' @rdname exportedMethods
makeMemoisable.default <- function(x) {
  x
}

#' @export
#' @rdname exportedMethods
makeMemoisable.data.table <- function(x) {
  data.table::copy(x)
}

#' @export
#' @rdname exportedMethods
unmakeMemoisable <- function(x) {
  UseMethod("unmakeMemoisable")
}

#' @export
#' @rdname exportedMethods
unmakeMemoisable.default <- function(x) {
  x
}

#' Grep system calls
#'
#' A faster way of grepping the system call stack than just
#' `grep(sys.calls(), pattern = "test")`
#'
#' @param sysCalls The return from `sys.calls()`
#' @param pattern Character, passed to grep
#' @return
#' Numeric vector, equivalent to return from `grep(sys.calls(), pattern = "test")`,
#' but faster if `sys.calls()` is very big.
#'
#' @keywords internal
#' @export
#' @rdname grepSysCalls
.grepSysCalls <- function(sysCalls, pattern) {
  scallsFirstElement <- lapply(sysCalls, function(x) x[1])
  grep(scallsFirstElement, pattern = pattern)
}

#' Deal with class for saving to and loading from Cache or Disk
#'
#' This generic and some methods will do whatever is required to prepare an object for
#' saving to disk (or RAM) via e.g., `saveRDS`. Some objects (e.g., `terra`'s `Spat*`)
#' cannot be saved without first wrapping them. Also, file-backed objects are similar.
#'
#' @param obj Any arbitrary R object.
#' @param filebackedPath Directory under which file-backed objects (e.g., a file-backed `SpatRaster`)
#'   are anchored and, with `copyFiles = TRUE`, stored (in `cacheOutputs/`). `Cache()` uses its
#'   `cachePath`; outside of `Cache()` it is any directory, e.g., the one holding an `.rds`.
#' @param cachePath Deprecated; the former name of `filebackedPath`. It still works, with a message.
#' @param ... Arguments passed to methods. For a file-backed `SpatRaster`, `copyFiles = TRUE`
#'   copies the backing file(s) into `cacheOutputs/` under `filebackedPath` (as `Cache()` does), so
#'   the wrapped object can be saved with `saveRDS` and restored by `.unwrap(obj, filebackedPath)`
#'   even if the original file is gone. The default `FALSE` only records the file's location.
#' @inheritParams Cache
#' @inheritParams loadFromCache
#'
#' @return Returns an object that can be saved to disk e.g., via `saveRDS`.
#'
#' @export
#' @rdname dotWrap
.wrap <- function(obj, ...) {
  UseMethod(".wrap")
}

#' @export
#' @rdname dotWrap
.wrap.list <- function(obj, filebackedPath = getOption("reproducible.cachePath"), preDigest, drv = getDrv(getOption("reproducible.drv", NULL)),
                       conn = getOption("reproducible.conn", NULL),
                       verbose = getOption("reproducible.verbose"), outputObjects = NULL,
                       cacheId = NULL, ..., cachePath) {
  filebackedPath <- .filebackedPath(filebackedPath, missing(filebackedPath), cachePath, missing(cachePath))

  if (!is.null(outputObjects)) {
    allObjs <- names(obj)
    nullify <- setdiff(allObjs, outputObjects)
    obj[nullify] <- NULL
  }

  attrsOrig <- attributes(obj)
  ## this is not calling the right method:
  # obj <- lapply(obj, .wrap, preDigest = preDigest, filebackedPath = filebackedPath, drv = drv,
                # conn = conn, verbose = verbose, ...)

  obj <- lapply(obj, function(objj, ...) {
    .wrap(objj, ...)
  }, preDigest = preDigest, filebackedPath = filebackedPath, drv = drv,
     conn = conn, verbose = verbose, cacheId = cacheId, ...)
  hasTagAttr <- lapply(obj, function(x) attr(x, "tags"))
  tagAttr <- unname(unlist(hasTagAttr)) # this removed name
  if (length(tagAttr)) {
    if (is.null(attrsOrig[["tags"]])) {
      newList <- tagAttr
    } else {
      newList <- try(c(attrsOrig[["tags"]], tagAttr))
    }
    attrsOrig[["tags"]] <- newList
  }
  if (!is.null(attrsOrig)) {
    for (tt in intersect(names(attrsOrig), c(".Cache", "tags", callInCache)))
      attr(obj, tt) <- attrsOrig[[tt]]
  }
  obj
}

#' @export
#' @rdname dotWrap
.wrap.environment <- function(obj, filebackedPath = getOption("reproducible.cachePath"), preDigest, drv = getDrv(getOption("reproducible.drv", NULL)),
                              conn = getOption("reproducible.conn", NULL),
                              verbose = getOption("reproducible.verbose"), outputObjects = NULL,
                              cacheId = NULL, ..., cachePath) {
  filebackedPath <- .filebackedPath(filebackedPath, missing(filebackedPath), cachePath, missing(cachePath))
  if (!is.null(outputObjects)) {
    allObjs <- ls(obj)
    nullify <- setdiff(allObjs, outputObjects)
    rm(list = nullify, envir = obj)
  }

  if (length(ls(obj, all.names = TRUE)) > 0) {
    obj2 <- as.list(obj, all.names = TRUE)
    out <- .wrap(obj2, filebackedPath = filebackedPath, preDigest = preDigest, drv = drv,
                 conn = conn, verbose = verbose, outputObjects = outputObjects, cacheId = cacheId, ...)
    # obj <- Copy(obj)
    obj2 <- list2envAttempts(out, obj)
    if (!is.null(obj2)) obj <- obj2

  }
  obj
}

#' @export
#' @rdname dotWrap
#' @examples
#' # For SpatExtent
#' if (requireNamespace("terra")) {
#'   ex <- terra::ext(c(0, 2, 0, 3))
#'   exWrapped <- .wrap(ex)
#'   ex1 <- .unwrap(exWrapped)
#' }
#'
.wrap.default <- function(obj, filebackedPath = getOption("reproducible.cachePath"), preDigest, drv = getDrv(getOption("reproducible.drv", NULL)),
                          conn = getOption("reproducible.conn", NULL),
                          verbose = getOption("reproducible.verbose"), outputObjects = NULL,
                          cacheId = NULL, ..., cachePath) {
  pathGiven <- !missing(filebackedPath) || !missing(cachePath)
  filebackedPath <- .filebackedPath(filebackedPath, missing(filebackedPath), cachePath, missing(cachePath))
  rasters <- is(obj, "Raster")
  atts <- attributes(obj)
  reassignAtts <- TRUE
  if (any(rasters)) {
    .requireNamespace("raster", stopOnFALSE = TRUE)
    objOrig <- obj
    obj <- .prepareFileBackedRaster(obj,
                                    repoDir = filebackedPath,
                                    overwrite = FALSE, drv = drv, conn = conn,
                                    verbose = verbose
    )
    isFromDisk <- raster::fromDisk(obj)

    # have to reset all these attributes on the rasters as they were undone in prev steps
    hasFromDisk <- if (!is.null(atts$tags)) startsWith(atts$tags, "fromDisk") else FALSE

    if (any(hasFromDisk)) {
      atts$tags[hasFromDisk] <- paste("fromDisk", sep = ":", isFromDisk)
    } else {
      atts$tags <- c(atts$tags, paste("fromDisk", sep = ":", isFromDisk))
    }

    attr(obj, "tags") <- atts$tags
    obj <- .setSubAttrInList(obj, ".Cache", "newCache", atts$.Cache$newCache)
    attr(obj, callInCache) <- atts$callInCache

    if (!identical(attr(obj, ".Cache")$newCache, atts$.Cache$newCache)) {
      stop("attributes are not correct 6")
    }
    if (!identical(attr(obj, callInCache), atts$callInCache)) {
      stop("attributes are not correct 7")
    }
    if (!identical(attr(obj, "tags"), atts$tags)) {
      stop("attributes are not correct 8")
    }

    if (!is.null(atts[["function"]])) {
      attr(obj, "function") <- atts[["function"]]
      if (!identical(attr(obj, "function"), atts[["function"]])) {
        stop("There is an unknown error 04")
      }
    }
    if (isFromDisk) {
      obj <- list(origRaster = Filenames(objOrig), cacheRaster = obj)
      attr(obj, "tags") <- c(
        attributes(obj$cacheRaster)$tags,
        paste0("origRaster:", obj$origRaster),
        paste0("cacheRaster:", Filenames(obj))
      )
    }
  }

  if (is(obj, "SpatVectorCollection")) {
    obj <- .wrap(as.list(obj), cacheId = cacheId)
    class(obj) <- "PackedSpatVectorCollection"
  }

  if (any(inherits(obj, c("SpatVector", "SpatRaster", "SpatExtent", "data.table")))) {
    ## a data.table only needs its deep copy below, not terra
    if (!is(obj, "data.table") && !requireNamespace("terra", quietly = TRUE)) {
      stop("Please install terra package")
    }
    # attrs <- attr(obj, ".Cache")

    # next is for terra objects --> terra::wrap is ridiculously slow for SpatVector objects; use
    #   custom version in reproducible where here
    useWrap <- TRUE
    if (.isSpatRaster(obj)) {
      if (all(nzchar(Filenames(obj)))) {
        useWrap <- FALSE
        obj <- wrapSpatRaster(obj, filebackedPath, cacheId = cacheId, ...)
      }
    } else if (is(obj, "SpatVector") && pathGiven) {
      useWrap <- FALSE
      obj <- wrapSpatVector(obj)
    } else if (is(obj, "SpatExtent")) {
      obj <- list(
        xmin = terra::xmin(obj), xmax = terra::xmax(obj),
        ymin = terra::ymin(obj), ymax = terra::ymax(obj)
      )
      attr(obj, "class") <- "PackedSpatExtent2"
      useWrap <- FALSE
      reassignAtts <- FALSE
    }
    if (is(obj, "data.table")) {
      obj <- data.table::copy(obj)
      useWrap <- FALSE
    }

    if (useWrap) {
      messageCache("wrapping terra object for saving...", verboseLevel = 2, verbose = verbose)
      obj <- terra::wrap(obj)
    } # let method dispatch work

    # attr(obj, ".Cache") <- attrs

    messageCache("\b Done!", verboseLevel = 2, verbose = verbose)
  }

  # put attributes back on the potentially packed object
  if (isTRUE(reassignAtts))
    obj <- attributesReassign(atts, obj)

  obj
}

#' @export
#' @rdname dotWrap
.unwrap.default <- function(obj, filebackedPath = getOption("reproducible.cachePath"), cacheId = NULL,
                            drv = getDrv(getOption("reproducible.drv", NULL)),
                            conn = getOption("reproducible.conn", NULL), ..., cachePath) {
  filebackedPath <- .filebackedPath(filebackedPath, missing(filebackedPath), cachePath, missing(cachePath))
  atts <- attributes(obj)
  if (any(inherits(obj, "PackedSpatVectorCollection"))) {
    obj <- lapply(obj, .unwrap)
    obj <- terra::svc(obj)
  }
  if (any(inherits(obj, c("PackedSpatRaster")))) {
    if (!requireNamespace("terra")) stop("Please install.packages('terra')")
    if (any(inherits(obj, "PackedSpatRaster"))) {
      obj <- terra::rast(obj)
    }

  } else if (is(obj, "Path")) {
    obj <- unwrapSpatRaster(obj, filebackedPath, cacheId = cacheId, ...)
    # obj2 <- try(unwrapSpatRaster(obj, filebackedPath, ...))
    # if (is(obj2, "try-error")) {
    #   browser()
    #   clearCache(cacheId = cacheId, x = filebackedPath, ask = FALSE, drv = drv, conn = conn)
    #   messageCache("Removing ", cacheId, " from the Cache as the file-backing is missing or corrupt")
    #   obj <- .returnNothing
    # } else {
    #   obj <- obj2
    # }
  }
  # put attributes back on the potentially packed object
  obj <- attributesReassign(atts, obj)

  obj
}

#' @export
#' @param cacheId Used strictly for messaging. This should be the cacheId of the object being recovered.
#'   Default is `NULL`.
#' @rdname dotWrap
.unwrap <- function(obj, ...) {
  UseMethod(".unwrap")
}

#' @export
#' @rdname dotWrap
.unwrap.environment <- function(obj, filebackedPath = getOption("reproducible.cachePath"), cacheId = NULL,
                                drv = getDrv(getOption("reproducible.drv", NULL)),
                                conn = getOption("reproducible.conn", NULL), ..., cachePath) {
  filebackedPath <- .filebackedPath(filebackedPath, missing(filebackedPath), cachePath, missing(cachePath))
  # the as.list doesn't get everything. But with a simList, this is OK; rest will stay
  atts <- attributes(obj)
  # if (!is.null(obj$fireSense_dataPrepFit$.objects$studyAreaUnion)) browser()
  objList <- as.list(obj, all.names = TRUE) # don't overwrite everything, just the ones in the list part; but need .mods, .objects etc.

  outList <- .unwrap(objList, filebackedPath = filebackedPath, cacheId = cacheId, drv = drv, conn = conn, ...)
  output2 <- list2envAttempts(outList, obj) # don't return it if the list2env retured nothing (a normal environment situation; not simList)
  if (!is.null(output2)) obj <- output2

  # put attributes back on the potentially packed object
  obj <- attributesReassign(atts, obj)

  obj
}

#' @export
#' @rdname dotWrap
.unwrap.list <- function(obj, filebackedPath = getOption("reproducible.cachePath"), cacheId = NULL,
                         drv = getDrv(getOption("reproducible.drv", NULL)),
                         conn = getOption("reproducible.conn", NULL), ..., cachePath) {
  filebackedPath <- .filebackedPath(filebackedPath, missing(filebackedPath), cachePath, missing(cachePath))
  atts <- attributes(obj)
  anyNames <- names(obj)
  # isSpatVector <- if (is.null(anyNames) || length(anyNames) == 0) FALSE else {
  #   identical(spatVectorNamesForCache, anyNames)
  # }
  FAIL <- FALSE
  # if (isTRUE(isSpatVector)) {
  #   obj <- unwrapSpatVector(obj)
  # } else {
    isRaster <- isTRUE("cacheRaster" %in% names(obj))
    if (isRaster) {
      obj <- unwrapRaster(obj, filebackedPath, cacheId)
    } else {
      obj <- lapply(obj, function(out) {
        ret <- .unwrap(out, filebackedPath, cacheId = cacheId, drv, conn, ...)
        if (is.character(ret))
          if (identical(.returnNothing, ret))
            FAIL <<- TRUE
        ret
      })
    }
  # }
  # put attributes back on the potentially packed object
  obj <- attributesReassign(atts, obj)

  if (isTRUE(FAIL))
    obj <- .returnNothing
  obj
}

#' @export
#' @rdname dotWrap
.unwrap.PackedSpatExtent2 <- function(obj, filebackedPath = getOption("reproducible.cachePath"), cacheId = NULL,
                                      drv = getDrv(getOption("reproducible.drv", NULL)),
                                      conn = getOption("reproducible.conn", NULL), ..., cachePath) {
  filebackedPath <- .filebackedPath(filebackedPath, missing(filebackedPath), cachePath, missing(cachePath))
  atts <- attributes(obj)
  obj <- terra::ext(unlist(obj))
  # put attributes back on the potentially packed object
  obj <- attributesReassign(atts, obj)

  obj

}


#' @export
#' @rdname dotWrap
.unwrap.PackedSpatVector2 <- function(obj, filebackedPath = getOption("reproducible.cachePath"), cacheId = NULL,
                            drv = getDrv(getOption("reproducible.drv", NULL)),
                            conn = getOption("reproducible.conn", NULL), ..., cachePath) {
  filebackedPath <- .filebackedPath(filebackedPath, missing(filebackedPath), cachePath, missing(cachePath))
  atts <- attributes(obj)
  obj <- unwrapSpatVector(obj)
  # put attributes back on the potentially packed object
  obj <- attributesReassign(atts, obj)

  obj

}

#' @export
#' @rdname dotWrap
.unwrap.data.table <- function(obj, filebackedPath = getOption("reproducible.cachePath"), cacheId = NULL,
                                     drv = getDrv(getOption("reproducible.drv", NULL)),
                                     conn = getOption("reproducible.conn", NULL), ..., cachePath) {
  filebackedPath <- .filebackedPath(filebackedPath, missing(filebackedPath), cachePath, missing(cachePath))
  atts <- attributes(obj)
  obj <- data.table::copy(obj)
  # put attributes back on the potentially packed object
  obj <- attributesReassign(atts, obj)

  obj

}

#' @export
#' @rdname dotWrap
.unwrap.PackedSpatVector <- function(obj, filebackedPath = getOption("reproducible.cachePath"), cacheId = NULL,
                                      drv = getDrv(getOption("reproducible.drv", NULL)),
                                      conn = getOption("reproducible.conn", NULL), ..., cachePath) {
  filebackedPath <- .filebackedPath(filebackedPath, missing(filebackedPath), cachePath, missing(cachePath))
  atts <- attributes(obj)
  obj <- terra::vect(obj)
  # put attributes back on the potentially packed object
  obj <- attributesReassign(atts, obj)

  obj

}

filenameInCacheWPrefix <- function(obj, cacheId = NULL, relative = TRUE) {
  # cacheId will be missing if it is in e.g., prepInputs without Cache
  if (!is.null(obj)) {
    filenameInCache <- if (is.null(cacheId)) obj else .prefix(obj, prefixCacheId(cacheId))
    if (isTRUE(relative))
      obj <- basename2(filenameInCache)
    else
      obj <- filenameInCache
  }
  obj
}
