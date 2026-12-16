#' Low-level functions to create and work with a cache
#'
#' **These are intended for advanced use only.**
#'
#' @param cachePath A path describing the directory in which to create
#'   the database file(s)
#'
#' @inheritParams Cache
#'
#' @param drv A driver, passed to `dbConnect`
#'
#' @param force Logical. Should it create a cache in the `cachePath`,
#'   even if it already exists, overwriting.
#'
#' @details
#' - `createCache()` will create a Cache folder structure and necessary files, based on
#' the particular `drv` or `conn` provided;
#'
#' @return
#' - `createCache()` returns `NULL` (invisibly) and intended to be called for side effects;
#'
#' @export
#' @importFrom data.table data.table
#' @rdname CacheHelpers
#'
#' @examples
#' data.table::setDTthreads(2)
#' newCache <- tempdir2()
#' createCache(newCache)
#'
#' out <- Cache(rnorm(1), cachePath = newCache)
#' cacheId <- gsub("cacheId:", "", attr(out, "tags"))
#' loadFromCache(newCache, cacheId = cacheId)
#'
#' rmFromCache(newCache, cacheId = cacheId)
#'
#' # clean up
#' unlink(newCache, recursive = TRUE)
#'
createCache <- function(cachePath = getOption("reproducible.cachePath"),
                        drv = getDrv(getOption("reproducible.drv", NULL)),
                        conn = getOption("reproducible.conn", NULL), force = FALSE,
                        verbose = getOption("reproducible.verbose")) {
  alreadyExists <- CacheIsACache(cachePath, drv = drv, conn = conn, create = TRUE, verbose = verbose)
  if (alreadyExists && force == FALSE) {
    messageCache("Cache already exists at ", cachePath, " and force = FALSE. Not creating new cache.",
      verbose = verbose
    )
    return(invisible(cachePath))
  }

  checkPath(cachePath, create = TRUE)
  checkPath(CacheStorageDir(cachePath), create = TRUE)
  if (useDBI()) {
    .createCache(cachePath = cachePath, drv = drv, conn = conn)
  }

  invisible(NULL)
}

#' @keywords internal
.createCache <- function(cachePath, drv, conn) {
  if (is.null(conn)) {
    conn <- dbConnectAll(drv, cachePath = cachePath)
    on.exit(DBI::dbDisconnect(conn))
  }
  dt <- .emptyCacheTable

  # Some tough to find cases where stalls on dbWriteTable -- this *may* prevent some
  a <- retry(
    retries = 250, exponentialDecayBase = 1.01,
    quote(DBI::dbListTables(conn))
  )

  if (isTRUE(!CacheDBTableName(cachePath, drv) %in% a)) {
    # retry(retries = 5, exponentialDecayBase = 1.5, quote(
    try(DBI::dbWriteTable(conn, CacheDBTableName(cachePath, drv), dt,
      overwrite = FALSE,
      field.types = c(
        cacheId = "text", tagKey = "text",
        tagValue = "text", createdDate = "text"
      )
    ), silent = TRUE)
  }
  .ensureCacheIdIndex(conn, CacheDBTableName(cachePath, drv), cachePath)
  # )
}

## SQL literals of `x`, comma separated, quoted by the connection (for `IN (...)` and `= ...`)
.sqlValues <- function(conn, x) paste(DBI::dbQuoteString(conn, as.character(x)), collapse = ", ")

## An index on cacheId, so that a lookup of one entry does not read the whole table (a table
## has about 11 rows per entry: 5.5 million rows for 500,000 entries). It is made with the table,
## and once per session for a table made before the index existed. Failure (e.g., a read-only
## database) only leaves lookups as slow as they were.
.ensureCacheIdIndex <- function(conn, dbTabNam, cachePath) {
  key <- paste0(normPath(cachePath), "|", dbTabNam)
  if (isTRUE(.pkgEnv$cacheIdIndexed[[key]])) return(invisible(TRUE))
  qry <- paste0("CREATE INDEX IF NOT EXISTS ", DBI::dbQuoteIdentifier(conn, paste0(dbTabNam, "_cacheId")),
                " ON ", DBI::dbQuoteIdentifier(conn, dbTabNam), " (\"cacheId\")")
  ok <- try({
    res <- retry(retries = 15, exponentialDecayBase = 1.01, quote(DBI::dbSendStatement(conn, qry)))
    DBI::dbClearResult(res)
  }, silent = TRUE)
  ok <- !is(ok, "try-error")
  if (ok) {
    if (is.null(.pkgEnv$cacheIdIndexed)) .pkgEnv$cacheIdIndexed <- list()
    .pkgEnv$cacheIdIndexed[[key]] <- TRUE
  }
  invisible(ok)
}

#' Save an object to Cache
#'
#' This is not expected to be used by a user as it requires that the `cacheId` be
#' calculated in exactly the same as it calculated inside `Cache`
#' (which requires `match.call` to match arguments with their names, among other things).
#'
#' @inheritParams Cache
#'
#' @param cacheId The hash string representing the result of `.robustDigest`
#'
#' @param obj The R object to save to the cache
#'
#' @param linkToCacheId Optional. If a `cacheId` is provided here, then a `file.link`
#'   will be made to the file with that `cacheId` name in the cache repo.
#'   This is used when identical outputs exist in the cache. This will save disk space.
#'
#' @return
#' This is used for its side effects, namely, it will add the object to the cache and
#' cache database.
saveToCache <- function(cachePath = getOption("reproducible.cachePath"),
                        cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                        drv = getDrv(getOption("reproducible.drv", NULL)),
                        conn = getOption("reproducible.conn", NULL), obj, userTags, cacheId,
                        linkToCacheId = NULL,
                        verbose = getOption("reproducible.verbose")) {

  # saveToCache can be coming from a few places, not just Cache
  if (isTRUE(cacheSaveFormat %in% c(.qsFormat)))
    cacheSaveFormat <- getOption("reproducible.qsFormat", .qs2Format)

  if (useDBI()) {
    if (is.null(conn)) {
      conn <- dbConnectAll(drv, cachePath = cachePath)
      on.exit(DBI::dbDisconnect(conn))
    }
    if (is.list(conn))
      conn <- conn[[cachePath]]
  }

  if (missing(userTags)) userTags <- otherFunctions
  if (length(userTags) == 0) userTags <- otherFunctions
  if (NCOL(userTags) > 1) {
    tagKey <- userTags$tagKey
    tagValue <- userTags$tagValue
  } else {
    tagKey <- sub(userTags, pattern = ":.*$", replacement = "")
    tagValue <- sub(userTags, pattern = "^[^:]*:", replacement = "")
  }

  fts <- CacheStoredFile(cachePath, cacheId, obj = obj, cacheSaveFormat = cacheSaveFormat) # this includes the extra files

  # TRY link first, if there is a linkToCacheId, but some cases will fail; not sure what these cases are
  if (!is.null(linkToCacheId)) {
    ftL <- CacheStoredFile(cachePath, linkToCacheId, obj = obj, cacheSaveFormat = cacheSaveFormat,
                           readOnly = TRUE)
    ftLfs <- file.size(ftL)
    out <- if (isTRUE(all(ftLfs > 0))) {# means corrupted if file.size is 0
      suppressWarnings({
        try(file.link(from = ftL, to = fts), silent = TRUE)
      })
    } else {
      # maybe could be deleting those files here because they are corrupted;
      #  but should happen whenever they are needed
      FALSE
    }

    if (is(out, "try-error") || !all((out %in% TRUE))) {
      linkToCacheId <- NULL
    } else {
      .message$FileLinkUsed(ftL, fts, verbose)
      # messageCache("  (A file with identical properties already exists in the Cache: ", basename(ftL), "; ")
      # messageCache("    The newly added (", basename(fts), ") is a file.link to that file)",
      #   verbose = verbose
      # )
    }
    fs <- file.size(fts)
  }

  # Save to db file first, then storage file
  dt <- metadataDT(cacheId, tagKey, tagValue)

  # dt <- data.table(
  #   "cacheId" = cacheId, "tagKey" = tagKey,
  #   "tagValue" = tagValue, "createdDate" = as.character(Sys.time())
  # )
  if (!useDBI()) {
    dtFile <- saveDBFileSingle(dt = dt, cachePath, cacheId, cacheSaveFormat = cacheSaveFormat)
  } else {
    # fl <- "/home/emcintir/tmp/usingDBI.rds"
    # usingDBI <- if (file.exists(fl)) readRDS(fl) else 1
    # usingDBI <- ifelse(length(usingDBI) < 1, 1, usingDBI  + 1)
    # saveRDS(usingDBI, file = fl)
    a <- retry(retries = 250, exponentialDecayBase = 1.01, quote(
      DBI::dbAppendTable(conn, CacheDBTableName(cachePath, drv), dt)
    ))
  }

  if (is.null(linkToCacheId)) {
    fs <- saveFilesInCacheFolder(cachePath = cachePath, obj, fts, cacheId = cacheId,
                                 cacheSaveFormat = cacheSaveFormat)
  }

  fsChar <- as.character(fs)

  tagKeyHasFS <- tagKey %in% "file.size"
  if (isFALSE(any(tagKeyHasFS))) {
    tagKey <- c(tagKey, "file.size")
    tagValue <- c(tagValue, fsChar)
  } else {
    tagValue[tagKeyHasFS] <- fsChar
  }

  # Compare the file size with the object size -- to test for "captured environments"
  #  There is a buffer of 4x, plus file sizes are smaller than binary size with qs defaults
  #  So effectively, it is like 6x buffer to try to avoid false positives.
  if (isTRUE(sum(fs) > 1e4)) {
    whichOS <- which(tagKey == "object.size")
    if (length(whichOS)) {
      objSize <- if (identical(unname(tagValue[whichOS]), "NA")) NA else as.numeric(tagValue[whichOS])
      fsBig <- (objSize * 4) < fs

      if (isTRUE(fsBig)) {
        messageCache("Object with cacheId ", cacheId, " appears to have a much larger size ",
                     "on disk than in memory. ",
                     "This usually means that the object has captured an environment with ",
                     "many objects due to how a function or a formula is defined. ",
                     "Usually, a solution involves using quote and eval around the formulas ",
                     "and defining functions in a package or otherwise clean space, ",
                     "i.e., not inside another function.\n",
                     "See http://adv-r.had.co.nz/memory.html#gc and 'capturing environments'.",
                     verbose = verbose
        )
      }
    }
  }

  return(obj)
}

#' @inheritParams CacheStoredFile
#'
#' @param fullCacheTableForObj The result of `showCache`, but subsetted for only
#'   the `cacheId` being loaded or selected
#'
#' @param .dotsFromCache Optional. Used internally.
#'
#' @param .functionName Optional. Used for messaging when this function is called from `Cache`
#'
#' @param preDigest The list of `preDigest` that comes from `CacheDigest` of an object
#'
#' @details
#' - `loadFromCache()` retrieves a single object from the cache, given its `cacheId`;
#'
#' @return
#' - `loadFromCache()` returns the object from the cache that has the particular `cacheId`;
#'
#' @export
#' @rdname CacheHelpers
loadFromCache <- function(cachePath = getOption("reproducible.cachePath"),
                          cacheId, preDigest,
                          fullCacheTableForObj = NULL,
                          ## Leave unset (NULL) as NULL -- forcing it to rds here made an
                          ## existing qs2 entry look like the "wrong" format below and
                          ## triggered a spurious convert-to-rds. CacheStoredFile() treats
                          ## NULL as "read whatever is on disk".
                          cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                          .functionName = NULL, .dotsFromCache = NULL,
                          drv = getDrv(getOption("reproducible.drv", NULL)),
                          conn = getOption("reproducible.conn", NULL),
                          verbose = getOption("reproducible.verbose")) {
  if (verbose > 3) {
    startLoadTime <- Sys.time()
  }

  if (length(cacheId) > 1) {
    cacheId <- unique(cacheId)
  }

  isMemoised <- .isMemoised(cacheId, cachePath = cachePath)
  # isMemoised <- NA
  # if (isTRUE(getOption("reproducible.useMemoise"))) {
  #   isMemoised <- exists(cacheId, envir = memoiseEnv(cachePath))
  if (isTRUE(isMemoised)) {
    obj <- memoiseGet(cacheId, cachePath, drv = drv, conn = conn)
  }
  # }
  if (isTRUE(cacheSaveFormat %in% c(.qsFormat)))
    cacheSaveFormat <- getOption("reproducible.qsFormat", .qs2Format)

  if (!isTRUE(isMemoised)) {
    # Put this in a loop -- try the cacheSaveFormat that the user requested, but switch back if can't do it
    for (i in 1:2) {
      f <- CacheStoredFile(cachePath, cacheId, cacheSaveFormat, readOnly = TRUE)
      f <- unique(f) # It is OK if there is a vector of unique cacheIds e.g., loadFromCache(showCache(userTags = "hi")$cacheId)

      # First test if it is correct cacheSaveFormat
      obj <- loadFromCacheSwitchFormat(f, verbose, cachePath, fullCacheTableForObj, cacheId, preDigest, drv, conn)
      if (!is.null(obj))
        return(obj)
      # if (!all(file.exists(f))) {
      #   sameCacheID <- dir(dirname(f), pattern = filePathSansExt(basename(f)))
      #   if (!useDBI() || length(sameCacheID) > 1) {
      #     sameCacheID <- onlyStorageFiles(sameCacheID)
      #   }
      #
      #   if (length(sameCacheID)) {
      #     # if (!identical(.whereInStack("sim"), .GlobalEnv)) {
      #     #   cacheSaveFormat <- setdiff(c(.rdsFormat, .qsFormat), cacheSaveFormat)
      #     #   message("User tried to change options('reproducible.cacheSaveFormat') for an ",
      #     #           "existing cache, while using a simList. ",
      #     #           "This currently does not work. Keeping the ",
      #     #           "option at: ", cacheSaveFormat)
      #     #   next
      #     # }
      #
      #     messageCache(.message$changingFormat(prevFile = sameCacheID, newFile = f),
      #                  verbose = verbose)
      #     #messageCache("     (Changing cacheSaveFormat of Cache entry from ", fileExt(sameCacheID), " to ",
      #     #             fileExt(f), ")",
      #     obj <- loadFromCache(
      #       cachePath = cachePath, fullCacheTableForObj = fullCacheTableForObj,
      #       cacheId = cacheId,
      #       cacheSaveFormat = fileExt(sameCacheID),
      #       preDigest = preDigest,
      #       verbose = verbose
      #     )
      #
      #     obj2 <- .wrap(obj, cachePath = cachePath, drv = drv, conn = conn)
      #     fs <- saveToCache(
      #       obj = obj2, cachePath = cachePath, drv = drv, conn = conn,
      #       cacheId = cacheId
      #     )
      #     rmFromCache(
      #       cachePath = cachePath, cacheId = cacheId, drv = drv, conn = conn,
      #       cacheSaveFormat = fileExt(sameCacheID)
      #     )
      #     return(obj)
      #   }
      # }
      # Need exclusive lock

      obj <- loadFile(f, cacheId = cacheId, cachePath = cachePath,
                      drv = drv, conn = conn, verbose = verbose)#, cacheSaveFormat = cacheSaveFormat)
      ## memoise the wrapped object, before .unwrap() (which unwraps a simList in place); see
      ## wrapSaveToCache() for why the memoised entry is the wrapped form
      if (getOption("reproducible.useMemoise") %in% TRUE) {
        memoiseAssign(cacheId, obj, cachePath)
      }
      obj <- .unwrap(obj,
                     filebackedPath = cachePath,
                     cacheId = cacheId,
                     drv = drv, conn = conn
      )
      break # if you got this far, then break out of the for i loop
    }
  }

  # Class-specific message
  useMemoise <- if (getOption("reproducible.useMemoise") %in% TRUE) TRUE else NA
  fromMemoise <- isMemoised && useMemoise
  loadFromMgs <- .cacheMessage(obj, .functionName, fromMemoise = fromMemoise, verbose = verbose)

  # bug that affects Caching of functions that have an argument called "objects": PR#403
  if ("object" %in% names(.dotsFromCache))
    .dotsFromCache <- .dotsFromCache[setdiff(names(.dotsFromCache), "object")]

  obj <- do.call(.prepareOutput, args = append(list(object = obj, cachePath), .dotsFromCache))


  if (verbose > 3) {
    endLoadTime <- Sys.time()
    verboseDF <- data.frame(
      functionName = .functionName,
      component = gsub("(.+)(ed)(.+) result from.+$", "\\1ing\\3", loadFromMgs),
      elapsedTime = as.numeric(difftime(endLoadTime, startLoadTime, units = "secs")),
      units = "secs",
      stringsAsFactors = FALSE
    )

    if (exists("verboseTiming", envir = .reproEnv)) {
      .reproEnv$verboseTiming <- rbind(.reproEnv$verboseTiming, verboseDF)
    }
  }

  obj
}

#' @param sc a cache tags `data.table` object
#' @param elem character string specifying a `tagKey` value to match
#' @param ifNot character (or NULL) specifying the return value to use if `elem` not matched
#'
#' @details
#' - `extractFromCache()` retrieves a single `tagValue` from the cache based on
#' the `tagKey` of `elem`;
#'
#' @return
#' - `extractFromCache()` returns the `tagValue` from the cache corresponding to `elem` if found,
#' otherwise the value of `ifNot`;
#'
#' @export
#' @rdname CacheHelpers
extractFromCache <- function(sc, elem, ifNot = NULL) {
  rowNum <- sc[["tagKey"]] %in% elem
  elemExtracted <- if (any(rowNum)) {
    sc[["tagValue"]][rowNum]
  } else {
    ifNot
  }
  elemExtracted
}

#' @details
#' - `rmFromCache()` removes one or more items from the cache, and updates the cache
#' database files.
#'
#' @return
#' - `rmFromCache()` returns `NULL` (invisibly) and is intended to be called for side effects;
#'
#' @export
#' @inheritParams loadFile
#' @rdname CacheHelpers
rmFromCache <- function(cachePath = getOption("reproducible.cachePath"),
                        cacheId, drv = getDrv(getOption("reproducible.drv", NULL)),
                        conn = getOption("reproducible.conn", NULL),
                        ## Unset (NULL) is left as-is, not forced to rds: removing an
                        ## entry should find it in whatever format it is actually
                        ## stored in (CacheStoredFile()/CacheDBFileSingle() treat
                        ## NULL as "check").
                        cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                        verbose = getOption("reproducible.verbose"), ...) {
  # backwards compatibility
  if (!is.null(list(...)$format))
    cacheSaveFormat <- list(...)$format

  if (useDBI()) {
    if (is.null(conn)) {
      conn <- dbConnectAll(drv, cachePath = cachePath, create = FALSE)
      on.exit(DBI::dbDisconnect(conn))
    }
    # from https://cran.r-project.org/web/packages/DBI/vignettes/spec.html
    query <- paste0("DELETE FROM ", DBI::dbQuoteIdentifier(conn, CacheDBTableName(cachePath, drv)),
                    " WHERE \"cacheId\" IN (", .sqlValues(conn, cacheId), ")")
    res <- DBI::dbSendQuery(conn, query)

    if (FALSE) { # this is the "unsafe" version
      query <- paste0("DELETE FROM \"", CacheDBTableName(cachePath, drv), "\" WHERE \"cacheId\" = $1")
      res <- DBI::dbSendStatement(conn, query)
      DBI::dbBind(res, list(cacheId))
    }

    DBI::dbClearResult(res)
  } else {
    for (id in cacheId) { # one entry at a time: each lock is released before the next is taken
      withLockFile(CacheTagLockFile(cachePath, id),
                   unlink(CacheDBFileSingle(cachePath = cachePath, cacheId = id, cacheSaveFormat = cacheSaveFormat)))
    }
  }
  unlink(CacheStoredFile(cachePath, cacheId = cacheId, cacheSaveFormat = cacheSaveFormat, readOnly = TRUE))
}

dbConnectAll <- function(drv = getDrv(getOption("reproducible.drv", NULL)),
                         cachePath = getOption("reproducible.cachePath"),
                         conn = getOption("reproducible.conn", NULL), create = TRUE,
                         verbose = getOption("reproducible.verbose")) {
  args <- list(drv = drv)
  if (is(drv, "SQLiteDriver")) {
    args <- append(args, list(
      dbname = CacheDBFile(cachePath, drv = drv, conn = conn),
      synchronous = NULL
    ))
  }
  conn <- try(do.call(DBI::dbConnect, args), silent = TRUE)
  if (is(conn, "try-error")) {
    messageCache("There is no Cache at this location", verbose = verbose)
    return(invisible(NULL))
  }
  .sqlitePragmas(conn)
  conn
}

## PRAGMA is SQLite-specific syntax. `reproducible.drv`/`reproducible.conn` accept any DBI backend
## (RPostgres is the documented other one), and those error on PRAGMA, so gate on the connection
## actually being SQLite. Also skips safely when dbConnectAll() failed and returned NULL.
## Every connection waits for a busy database. WAL mode is stored in the database file, so it is
## switched on only if the database is not in it: the switch needs an exclusive database lock,
## which several processes opening the cache at once (they share the entry's lock) would contend
## for. If a concurrent process holds the database during the one switch, "database is locked" is
## left for the next connection to settle; any other error is raised.
.sqlitePragmas <- function(conn) {
  if (!is(conn, "SQLiteConnection")) return(invisible(conn))
  DBI::dbExecute(conn, "PRAGMA busy_timeout=5000;")
  if (!identical(tolower(DBI::dbGetQuery(conn, "PRAGMA journal_mode;")[[1]]), "wal"))
    tryCatch(DBI::dbGetQuery(conn, "PRAGMA journal_mode=WAL;"),
             error = function(e) if (!grepl("database is locked", conditionMessage(e), fixed = TRUE)) stop(e))
  invisible(conn)
}

.emptyCacheTable <- data.table::data.table(
  cacheId = character(), tagKey = character(),
  tagValue = character(), createdDate = character()
)



#' Add a Tag to a Cached Object in the Repository
#'
#' This hidden function appends a single tag (key-value pair) to the metadata
#' of a cached object identified by its `cacheId`. Tags can be stored either in
#' a database (via DBI) or in a file-based cache system.
#'
#' @param cacheId `character(1)`
#'   The unique identifier of the cached object. Must be of length 1.
#' @param cachePath `character(1)`
#'   Path to the cache directory. Defaults to `getOption("reproducible.cachePath")`.
#' @param tagKey `character(1)`
#'   The key for the tag. Defaults to `"accessed"` if not provided.
#' @param tagValue `character(1)`
#'   The value for the tag. Defaults to the current system time if not provided.
#' @param cacheSaveFormat `character(1)`
#'   Format used for saving cache files. Defaults to `getOption("reproducible.cacheSaveFormat")`.
#' @param drv A DBI driver object. Defaults to `getDrv(getOption("reproducible.drv", NULL))`.
#' @param conn A DBI connection object. If `NULL`, a new connection is created internally.
#' @param verbose `integer` or `logical`. If `> 0` or `TRUE`, print informational messages.
#'   Defaults to `getOption("reproducible.verbose")`.
#'
#' @details
#' This function is primarily used internally by the `reproducible` package to
#' maintain metadata about cached objects. It supports both database-backed and
#' file-based caching systems.
#'
#' @return `NULL` (invisibly). The function is called for its side effects.
#'
#' @rdname addTags
#' @examples
#' a <- Cache(rnorm(1))
#' .addTagsRepo(cacheId = gsub("cacheId:", "", attr(a, "tags")),
#'              tagKey = "status", tagValue = "processed")
#' showCache() # last entry is the above line
#'
#' @export
.addTagsRepo <- function(cacheId, cachePath = getOption("reproducible.cachePath"),
                         tagKey = character(), tagValue = character(),
                         cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                         drv = getDrv(getOption("reproducible.drv", NULL)),
                         conn = getOption("reproducible.conn", NULL),
                         verbose = getOption("reproducible.verbose")) {
  if (length(cacheId) > 0) {
    if (length(cacheId) > 1) stop(".addTagsRepo can only handle appending 1 tag at a time")
    curTime <- as.character(Sys.time())
    if (length(tagKey) < length(cacheId)) {
      tagKey <- "accessed"
    }
    if (length(tagValue) < length(cacheId)) {
      tagValue <- curTime
    }

    if (useDBI()) {
      # Cache() passes its whole named list of connections; pick this repo's, as
      # saveToCache()/searchInRepos() do.
      if (is.list(conn)) conn <- conn[[cachePath]]
      if (is.null(conn)) {
        conn <- dbConnectAll(drv, cachePath = cachePath, create = FALSE)
        on.exit(DBI::dbDisconnect(conn))
      }

      # Same insert as saveToCache(): dbAppendTable binds the values rather than
      # pasting them into the statement. A tagValue is arbitrary user text -- a
      # file path, a userTag, a url -- and one containing a single quote used to
      # produce invalid SQL here. Because that failure is deterministic, retry()
      # then re-ran it 250 times before giving up, turning one apostrophe into a
      # multi-minute hang.
      dt <- metadataDT(cacheId, tagKey, tagValue)
      retry(retries = 250, exponentialDecayBase = 1.01, quote(
        DBI::dbAppendTable(conn, CacheDBTableName(cachePath, drv), dt)
      ))
    } else {
      dt <- list(
        "cacheId" = cacheId, "tagKey" = tagKey,
        "tagValue" = tagValue,
        "createdDate" = as.character(Sys.time())
      )
      # dt <- data.table(
      #   "cacheId" = cacheId, "tagKey" = tagKey,
      #   "tagValue" = tagValue,
      #   "createdDate" = as.character(Sys.time())
      # )
      withLockFile(CacheTagLockFile(cachePath, cacheId), {
        dtFile <- CacheDBFileSingle(cachePath = cachePath, cacheId = cacheId, cacheSaveFormat = cacheSaveFormat)
        dt2 <- loadFile(dtFile,
                        cacheId = cacheId, cachePath = cachePath, # in case it needs swapCacheFormat
                        drv = drv, conn = conn, verbose = verbose)
        dt <- rbindlist(list(dt2, dt), fill = TRUE)
        saveFilesInCacheFolder(dt, dtFile, cachePath = cachePath, cacheId = cacheId,
                               cacheSaveFormat = cacheSaveFormat)
      })
    }
  }
}


#' Update or Add a Tag for a Cached Object
#'
#' Updates the value of an existing tag for a cached object identified by its
#' `cacheId`. If the tag does not exist and `add = TRUE`, the tag will be added.
#' This function supports both database-backed and file-based cache systems.
#'
#' @param cacheId `character(1)`
#'   Unique identifier of the cached object. Must be of length 1.
#' @param cachePath `character(1)`
#'   Path to the cache directory. Defaults to `getOption("reproducible.cachePath")`.
#' @param tagKey `character(1)`
#'   The key for the tag. Must be supplied.
#' @param tagValue `character(1)`
#'   The new value for the tag. Must be supplied.
#' @param add `logical(1)`
#'   If `TRUE`, adds the tag if it does not exist. Defaults to `TRUE`.
#' @param cacheSaveFormat `character(1)`
#'   Format used for saving cache files. Defaults to `getOption("reproducible.cacheSaveFormat")`.
#' @param drv A DBI driver object. Defaults to `getDrv(getOption("reproducible.drv", NULL))`.
#' @param conn A DBI connection object. If `NULL`, a new connection is created internally.
#'
#' @details
#' - If `useDBI()` returns `TRUE`, the tag update is performed in the database table.
#' - If no rows are affected and `add = TRUE`, the tag is inserted using `.addTagsRepo()`.
#' - For file-based caches, the function modifies the tag in the corresponding metadata file. The tag
#'   is left as one row: any other rows with the same `tagKey` for that `cacheId` are removed.
#'
#' @return `NULL` (invisibly). Called for its side effects.
#'
#' @seealso [`.addTagsRepo()`] for adding tags without updating.
#'
#' @rdname addTags
#' @examples
#' a <- Cache(rnorm(1))
#' # Update an existing tag
#' .updateTagsRepo(cacheId = gsub("cacheId:", "", attr(a, "tags")),
#'              tagKey = "status", tagValue = "second")
#'
#' # Add a tag if it doesn't exist
#' .updateTagsRepo(cacheId = gsub("cacheId:", "", attr(a, "tags")),
#'              tagKey = "status", tagValue = "new", add = TRUE)
#'
#' @export
.updateTagsRepo <- function(cacheId, cachePath = getOption("reproducible.cachePath"),
                            tagKey = character(), tagValue = character(),
                            add = TRUE,
                            cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                            drv = getDrv(getOption("reproducible.drv", NULL)),
                            conn = getOption("reproducible.conn", NULL),
                            verbose = getOption("reproducible.verbose")) {
  if (length(cacheId) > 0) {
    curTime <- as.character(Sys.time())
    if (length(tagKey) < length(cacheId)) {
      warning("tagKey and/or tagValue must both be supplied for .updateTagsRepo.")
      return(invisible())
    }
    if (length(cacheId) > 1) stop(".updateTagsRepo can only handle updating 1 tag at a time")
    if (useDBI()) {
      # Cache() passes its whole named list of connections; pick this repo's, as
      # saveToCache()/searchInRepos() do.
      if (is.list(conn)) conn <- conn[[cachePath]]
      if (is.null(conn)) {
        conn <- dbConnectAll(drv, cachePath = cachePath, create = FALSE)
        on.exit(DBI::dbDisconnect(conn))
      }

      # This is what the next code pair of lines does
      # dt <- data.table("cacheId" = cacheId, "tagKey" = "accessed",
      #                 "tagValue" = as.character(Sys.time()),
      #                 "createdDate" = as.character(Sys.time()))
      #
      # retry(quote(dbAppendTable(conn, CacheDBTableName(cachePath, drv), dt), retries = 15))
      # the values are quoted (see the note in .addTagsRepo() -- an unescaped single quote in
      # `tagValue` would otherwise produce invalid SQL)
      qry <- paste0("UPDATE ", DBI::dbQuoteIdentifier(conn, CacheDBTableName(cachePath, drv)),
                    " SET \"tagValue\" = ", .sqlValues(conn, as.character(tagValue)),
                    " WHERE \"cacheId\" = (", .sqlValues(conn, cacheId),
                    ") AND \"tagKey\" = (", .sqlValues(conn, tagKey), ")")
      rs <- # retry(retries = 250, exponentialDecayBase = 1.01, quote(
        DBI::dbSendStatement(conn, qry)
      # ))
      affectedAnyRows <- DBI::dbGetRowsAffected(rs) > 0
      DBI::dbClearResult(rs)
      if (!affectedAnyRows) {
        if (isTRUE(add)) {
          .addTagsRepo(cacheId, cachePath, tagKey, tagValue, cacheSaveFormat = cacheSaveFormat,
                       drv = drv, conn = conn)
        }
      }
    } else {
      dt <- data.table(
        "cacheId" = cacheId, "tagKey" = tagKey,
        "tagValue" = tagValue,
        "createdDate" = as.character(Sys.time())
      )
      withLockFile(CacheTagLockFile(cachePath, cacheId), {
        dtFile <- CacheDBFileSingle(cachePath = cachePath, cacheId = cacheId, cacheSaveFormat = cacheSaveFormat)
        dt3 <- loadFile(dtFile,
                        cacheId = cacheId, cachePath = cachePath, # in case it needs swapCacheFormat
                        drv = drv, conn = conn, verbose = verbose)
        tk <- tagKey
        rows <- which(dt3$tagKey == tk & dt3$cacheId == cacheId)
        if (add && length(rows) == 0) {
          dt3 <- rbindlist(list(dt3, dt), fill = TRUE)
        } else {
          ## the tag is one row: any further rows with this key (e.g., the `accessed` rows an older
          ## version appended on every hit) are dropped, so a bloated tag file shrinks here
          set(dt3, rows[1], "tagValue", dt$tagValue)
          if (length(rows) > 1) dt3 <- dt3[-rows[-1]]
        }
        saveFilesInCacheFolder(dt3, dtFile, cachePath = cachePath, cacheId = cacheId,
                               cacheSaveFormat = cacheSaveFormat)
      })
    }
  }
}



.cacheTagsSecondGroup <- c("class", "object.size", "fromDisk", "resultHash", "elapsedTimeFirstRun",
                           "reproducibleVersion")
.cacheTagsFirstGroup <- c("function", "userTags", "accessed", "inCloud", "elapsedTimeDigest", "preDigest")

.cacheTagsDefault <- c(.cacheTagsFirstGroup, .cacheTagsSecondGroup)

.cacheNumDefaultTags <- function() {
  length(setdiff(.cacheTagsDefault, .ignoreTagKeys())) # currently 7
}

.ignoreTagKeys <- function() {
  c("preDigest", otherFunctions, "accessed", "elapsedTimeLoad", "elapsedTimeFirstRun",
    "fromDisk", "origRaster", "cacheRaster", "userTags",
    "cacheId")
}

.cacheTableHashColName <- function() {
  "cacheId"
}

.cacheTableTagColName <- function(option = NULL) {
  "tagValue"
}

#' @inheritParams Cache
#'
#' @inheritParams createCache
#'
#' @return
#' - `CacheDBFile()` returns the name of the database file for a given Cache,
#' when `useDBI() == FALSE`, or `NULL` if `TRUE`;
#' - `CacheDBFiles()` (i.e,. plural) returns the name of all the database files for
#' a given Cache when `useDBI() == TRUE`, or `NULL` if `FALSE`;
#' - `CacheStoredFile()` returns the file path to the file with the specified hash value,
#' This can be loaded to memory with e.g., [loadFile()].;
#'
#' @export
#' @rdname CacheHelpers
#'
#' @examples
#' data.table::setDTthreads(2)
#' newCache <- tempdir2()
#'
#' # Given the drv and conn, creates the minimum infrastructure for a cache
#' createCache(newCache)
#'
#' CacheDBFile(newCache) # identifies the database file
#' CacheStorageDir(newCache) # identifies the directory where cached objects are stored
#'
#' out <- Cache(rnorm(1), cachePath = newCache)
#' cacheId <- gsub("cacheId:", "", attr(out, "tags"))
#' CacheStoredFile(newCache, cacheId = cacheId)
#'
#' # The name of the table inside the SQL database
#' CacheDBTableName(newCache)
#'
#' CacheIsACache(newCache) # returns TRUE
#'
#' # clean up
#' unlink(newCache, recursive = TRUE)
CacheDBFile <- function(cachePath = getOption("reproducible.cachePath"),
                        drv = getDrv(getOption("reproducible.drv", NULL)),
                        conn = getOption("reproducible.conn", NULL)) {
  type <- gsub("Driver", "", class(drv))

  if (useDBI()) {
    if (!is.null(conn)) {
      type <- gsub("Connection", "", class(conn))
    }
    #   }

    if (grepl(type, "SQLite")) {
      file.path(cachePath, "cache.db")
    } else {
      file.path(cachePath, "cache.txt")
    }
  } else {
    file.path(cachePath, "multifileDB.txt")
  }
}

#' @return
#' - `CacheStorageDir()` returns the name of the directory where cached objects are stored;
#'
#' @export
#' @rdname CacheHelpers
CacheStorageDir <- function(cachePath = getOption("reproducible.cachePath")) {
  file.path(cachePath, "cacheOutputs")
}

#' @param obj The optional object that is of interest; it may have an attribute "saveRawFile"
#'   that would be important.
#'
#' @param cacheId The cacheId or otherwise digested hash value, as character string.
#'
#' @param cacheSaveFormat The text string representing the file extension used normally by
#'   different save formats; currently only `"rds"` or `"qs"` (which now uses `qs2` package.
#'   Defaults to `getOption("reproducible.cacheSaveFormat", "rds")`
#' @param readOnly Logical. Only relevant during transition from `qs` to `qs2`.
#'   Essentially, during transition, `qs` objects can be read, but not saved.
#'   If `TRUE` then the `CacheStoredFile` can return a `.qs` file; if `FALSE`,
#'   then this will not be able to return `qs`; instead it will return `qs2`
#'   files.
#'
#' @return
#' - `CacheStoredFile` returns the file path to the file with the specified hash value;
#'
#' @export
#' @rdname CacheHelpers
CacheStoredFile <- function(cachePath = getOption("reproducible.cachePath"), cacheId,
                            cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                            obj = NULL, readOnly = FALSE) {
  if (missing(cacheId)) cacheId <- NULL
  ## cacheSaveFormat unset (NULL, the default) means the user has not chosen a
  ## format: find whatever is already on disk instead of assuming rds, which
  ## previously made an existing qs2 entry look "missing" and triggered a
  ## spurious convert-to-rds in loadFromCacheSwitchFormat(). "check" already
  ## does exactly this discovery (see formatCheck()), including falling back
  ## to rds when nothing exists yet (a brand-new cacheId). A NULL cacheId (a
  ## few callers use CacheStoredFile() just to get the storage dir) has
  ## nothing to discover, so go straight to rds rather than ask formatCheck()
  ## to search for a file with no name.
  if (is.null(cacheSaveFormat)) {
    cacheSaveFormat <- if (is.null(cacheId)) .rdsFormat else "check"
  }
  if (any(cacheSaveFormat %in% "check")) {
    cacheSaveFormat <- formatCheck(cachePath, cacheId, cacheSaveFormat = cacheSaveFormat)
  }
  csf <- cacheSaveFormat
  # qs <- grep(.qsFormat, .cacheSaveFormats, value = TRUE, ignore.case = TRUE)
  # rds <- grep(.rdsFormat, .cacheSaveFormats, value = TRUE, ignore.case = TRUE)
  csExtension <- if (isTRUE(any(c(.qsFormat, .qs2Format) %in% csf))) {
    if (isTRUE(readOnly)) {
      csf
    } else {
      qsForm <- getOption("reproducible.qsFormat", .qs2Format)
      qsForm
    }
  } else if (.rdsFormat %in% csf) {
    # convert from qs to qs2
    csf
  } else {
    if (is.character(cacheSaveFormat)) {
      cacheSaveFormat
    } else {
      .rdsFormat
    }
  }

  filename <- if (is.null(cacheId)) NULL else paste(cacheId, csExtension, sep = ".")

  if (length(cacheId) > 1) {
    filename <- vapply(filename, nextNumericName, FUN.VALUE = character(1))
    for (i in seq(filename[-1]) + 1) {
      filename[i] <- basename2(nextNumericName(filename[i - 1]))
    }
  }

  fns <- filenamesWithSidecars(obj)
  if (length(fns)) {
    dirs <- fs::is_dir(fns)
    if (isTRUE(any(dirs)))
      fns <- fns[dirs %in% FALSE]
  }
  fnsExtras <- basename2(fns)
  fnsExtras <- fnsExtras[nzchar(fnsExtras)]
  fnsExtras <- filenameInCacheWPrefix(fnsExtras, cacheId)
  file.path(CacheStorageDir(cachePath), c(filename, fnsExtras))
}

#' @return
#' - `CacheDBTableName()` returns the name of the table inside the SQL database, if that
#' is being used;
#'
#' @export
#' @rdname CacheHelpers
CacheDBTableName <- function(cachePath = getOption("reproducible.cachePath"),
                             drv = getDrv(getOption("reproducible.drv", NULL))) {
  if (!is(cachePath, "Path")) {
    cachePath <- asPath(cachePath, nParentDirs = 2)
  }
  if (useDBI()) {
    toGo <- attr(cachePath, "nParentDirs")
    cachePathTmp <- normPath(cachePath)
    newPath <- basename2(cachePathTmp)
    while (toGo > 1) {
      toGo <- toGo - 1
      cachePathTmp <- dirname(cachePathTmp)
      newPath <- paste(basename2(cachePathTmp), newPath, sep = "_")
    }
  } else {
    newPath <- "dt"
  }
  # SQLite can't handle numbers as initial character of a table name
  if (grepl("^[[:digit:]]", newPath)) {
    newPath <- paste0("_", newPath)
  }
  return(newPath)
}

## Is `conn` actually a connection to `cachePath`'s database file?
##
## `conn` defaults to the single global `getOption("reproducible.conn")` in most
## of the DBI helpers, and `Cache()` may work across several `cachePath`s, so a
## connection belonging to a *different* repo reaches these functions routinely.
## That matters in CacheIsACache(): there, a table-name mismatch is taken as
## evidence of a moved repository and triggers movedCache(), i.e. an
## `ALTER TABLE ... RENAME` -- which, if `conn` simply points somewhere else,
## silently renames the OTHER repo's table and corrupts it. A mismatch is only
## meaningful when the connection really is this cachePath's database.
##
## Returns FALSE when it cannot tell (no dbname, non-file backend, error), so
## the destructive branch stays opt-in on positive evidence.
connIsForCachePath <- function(conn, cachePath,
                               drv = getDrv(getOption("reproducible.drv", NULL))) {
  connDBFile <- tryCatch(DBI::dbGetInfo(conn)$dbname, error = function(e) NULL)
  if (is.null(connDBFile) || !is.character(connDBFile) || !nzchar(connDBFile[1])) {
    return(FALSE)
  }
  expected <- tryCatch(CacheDBFile(cachePath, drv = drv, conn = conn),
                       error = function(e) NULL)
  if (is.null(expected)) return(FALSE)
  isTRUE(normPath(connDBFile[1]) == normPath(expected))
}

#' @param create Logical. Currently only affects non \pkg{RSQLite} default drivers.
#'        If `TRUE` and there is no Cache database, the function will create one.
#'
#' @return
#' - `CacheIsACache()` returns a logical indicating whether the `cachePath` is currently
#' a `reproducible` cache database;
#'
#' @export
#' @rdname CacheHelpers
CacheIsACache <- function(cachePath = getOption("reproducible.cachePath"), create = FALSE,
                          drv = getDrv(getOption("reproducible.drv", NULL)),
                          conn = getOption("reproducible.conn", NULL),
                          verbose = getOption("reproducible.verbose")) {

  checkPath(cachePath, create = TRUE)
  if (useDBI()) {
    if (is.null(conn)) {
      conn <- dbConnectAll(drv, cachePath = cachePath)
      on.exit(DBI::dbDisconnect(conn))
    }
    type <- gsub("Connection", "", class(conn))
  }

  ret <- all(basename2(c(CacheDBFile(cachePath, drv, conn), CacheStorageDir(cachePath))) %in%
    list.files(cachePath))

  ## Need to check even if ret is TRUE because we may be in the process of changing
  convertDBbackendIfIncorrect(cachePath, drv, conn, verbose = verbose)

  needCreate <- FALSE
  if (useDBI()) {
    if (ret) {
      tablesInDB <- retry(
        retries = 250, exponentialDecayBase = 1.01,
        quote(DBI::dbListTables(conn))
      )
      tableShouldBe <- CacheDBTableName(cachePath)
      if (length(tablesInDB) == 1) {
        if (!any(tablesInDB %in% tableShouldBe) && grepl(type, "SQLite") &&
            connIsForCachePath(conn, cachePath, drv)) {
          warning(paste0(
            "The table in the Cache repo does not match the cachePath. ",
            "If this is because of a moved repository (i.e., files ",
            "copied), then it is being updated automatically. ",
            "If not, cache is in an error state. ",
            "You may need to delete the Cache"
          ))
          movedCache(cachePath, # old = tablesInDB,
            drv = drv, conn = conn
          )
        }
      }
      ret <- ret && any(grepl(tableShouldBe, tablesInDB))
    }

    if (isFALSE(ret) && isTRUE(create)) {
      if (grepl(type, "Pq")) {
        needCreate <- TRUE
      }
    }
  } else { # This is for DBI = FALSE
    if (isTRUE(create)) {
      needCreate <- TRUE
    }
  }
  if (isTRUE(needCreate)) {
    file.create(CacheDBFile(cachePath, drv = drv, conn = conn))
  }

  return(ret)
}

#' Deal with moved cache issues
#'
#' If a user manually copies a complete Cache folder (including the db file and rasters folder),
#' there are issues that must be addressed, depending on the Cache backend used.
#' If using DBI (e.g., RSQLite or Postgres), the db table must be renamed. Run
#' this function after a manual copy of a cache folder. See examples for one way to do that.
#'
#' @param  new Either the path of the new `cachePath` where the cache was moved or copied to, or
#'   the new DB Table Name
#' @param  old Optional, if there is only one table in the `new` cache path.
#'   Either the path of the previous `cachePath` where the cache was moved or copied from, or
#'   the old DB Table Name
#' @inheritParams Cache
#' @export
#' @details
#' When the backend database for a `reproducinle` cache is an SQL database, the files
#' on disk cannot be copied manually to a new location because they contain internal
#' tables. Because `reproducible` gives the main table a name based on the `cachePath`
#' path, calls to `Cache` will attempt to call this internally if it detects a
#' name mismatch.
#' @return
#' `movedCache` does not return anything; it is called for its side effects.
#'
#' @examples
#' data.table::setDTthreads(2)
#' tmpdir <- "tmpdir"
#' tmpCache <- "tmpCache"
#' tmpCacheDir <- normalizePath(file.path(tempdir(), tmpCache), mustWork = FALSE)
#' tmpdirPath <- normalizePath(file.path(tempdir(), tmpdir), mustWork = FALSE)
#' bb <- Cache(rnorm, 1, cachePath = tmpCacheDir)
#'
#' # Copy all files from tmpCache to tmpdir
#' froms <- normalizePath(dir(tmpCacheDir, recursive = TRUE, full.names = TRUE),
#'   mustWork = FALSE
#' )
#' dir.create(file.path(tmpdirPath, "rasters"), recursive = TRUE, showWarnings = FALSE)
#' dir.create(file.path(tmpdirPath, "cacheOutputs"), recursive = TRUE, showWarnings = FALSE)
#' file.copy(
#'   from = froms, overwrite = TRUE,
#'   to = gsub(tmpCache, tmpdir, froms)
#' )
#'
#' # Can use 'movedCache' to update the database table, though will generally
#' #   happen automatically, with message indicating so
#' movedCache(new = tmpdirPath, old = tmpCacheDir)
#' bb <- Cache(rnorm, 1, cachePath = tmpdirPath) # should recover the previous call
#'
movedCache <- function(new, old, drv = getDrv(getOption("reproducible.drv", NULL)),
                       conn = getOption("reproducible.conn", NULL),
                       verbose = getOption("reproducible.verbose")) {
  if (useDBI()) {
    if (is.null(conn)) {
      conn <- dbConnectAll(drv, cachePath = new)
      on.exit(DBI::dbDisconnect(conn))
    }

    tables <- DBI::dbListTables(conn)
    if (missing(old)) {
      if (length(tables) == 1) {
        messageCache("Assuming old database table is ", tables,
          verbose = verbose
        )
      } else {
        dbname <- try(conn@dbname, silent = TRUE)
        if (is(dbname, "try-error")) {
          dbname <- "conn"
        }
        stop("old not provided and there are more than one database table in ", )
      }
      old <- tables
      oldTable <- old
    } else {
      oldTable <- CacheDBTableName(old, drv = drv)
    }

    if (!any(tables == oldTable)) {
      stop("The 'old' table name does not appear inside the path to the 'new'")
    }
    newTable <- CacheDBTableName(new, drv = drv)

    qry <- paste0("ALTER TABLE ", DBI::dbQuoteIdentifier(conn, oldTable),
                  " RENAME TO ", DBI::dbQuoteIdentifier(conn, newTable))
    res <- retry(retries = 15, exponentialDecayBase = 1.01, quote(DBI::dbSendQuery(conn, qry)))
    # dbFetch(res)
    out <- DBI::dbClearResult(res)
  }
  return(invisible())
}


#' Load a file from the cache
#'
#' @param file `character(1)` specifying the path to the file to load.
#' @param cacheId `character(1)` the unique cache identifier of the object.
#' @param cachePath `character(1)` path to the cache directory.
#' @param drv A DBI driver object (e.g., `RSQLite::SQLite()`). Used when
#'   the cache format needs to be swapped.
#' @param conn A DBI connection object. If `NULL`, a new connection is
#'   created internally as needed.
#' @param verbose `integer` or `logical`. If `> 0` or `TRUE`, print
#'   informational messages. Defaults to `getOption("reproducible.verbose")`.
#' @param ... Allows `format` for backward compatibility.
#' @return the object loaded from `file`
#'
#' @keywords internal
loadFile <- function(file, cacheId, cachePath, # in case it needs swapCacheFormat
                     drv, conn, verbose = getOption("reproducible.verbose"), ...) {
  ## `fe` is the format implied by the file's extension, and is compared against
  ## the format that actually read it further down. It must be defined on BOTH
  ## branches: previously it was set only in the `else`, so supplying `format=`
  ## -- the only way to reach the swap-on-mismatch code -- failed with
  ## "object 'fe' not found".
  fe <- fileExt(file)
  if (!is.null(list(...)$format))
    cacheSaveFormat <- list(...)$format
  else
    cacheSaveFormat <- fe
  qsFormats <- c(.qsFormat, .qs2Format)
  isQsAny <- cacheSaveFormat %in% qsFormats
  # isQs2 <- cacheSaveFormat %in% .qs2Format
  # isQsAny <- isQs | isQs2

  if (isQsAny) {
    ## rds is tried last: 3.2.1.9046-9047 wrote some qs2-named tag files with
    ## saveRDS(). Reading them here lets the next tag write save them as qs2.
    csfs <- unique(c(cacheSaveFormat, qsFormats, .rdsFormat))
    firstErr <- NULL
    for (csf in csfs) {# put in order by fileextension; but could be wrong
      if (csf %in% c(.qs2Format))
        .requireNamespace(.qs2Format, stopOnFALSE = TRUE)
      else if (csf %in% .qsFormat) {
        ## qs is only needed for a file actually named .qs; as a fallback
        ## candidate, a missing qs must not hide the real read error.
        if (!identical(csf, fe) && !requireNamespace(.qsFormat, quietly = TRUE))
          next
        .requireNamespace(.qsFormat, stopOnFALSE = TRUE)
      }
      # obj <- qs2::qs_read(file[isQsAny], nthreads = getOption("reproducible.nThreads", 1))
      # if (FALSE) {
      funRead <- .cacheFileFuns()[.cacheFileFuns()[, 1] == csf, 2]
      funRead <- eval(parse(text = funRead))
        # obj <- funRead(file = file[isQsAny], nthreads = getOption("reproducible.nThreads", 1))
        # obj <- funRead(file = file[isQsAny], nthreads = getOption("reproducible.nThreads", 1))
      obj <- if (csf %in% .rdsFormat)
        try(readRDS(file = file[isQsAny]), silent = TRUE)
      else
        try(funRead(file = file[isQsAny], nthreads = getOption("reproducible.nThreads", 1)), silent = TRUE)
        # obj <- try2(funRead(file = file[isQsAny], nthreads = getOption("reproducible.nThreads", 1)), silent = TRUE)
      # }
        if (!is(obj, "try-error")) {
        ## An rds read of a qs file is a misnamed file, not a format change: keep
        ## the entry in its format rather than swapping it to rds.
        if (!identical(csf, fe) && !csf %in% .rdsFormat) {
          if (missing(cachePath))
            cachePath <- dirname(dirname(file))
          newFile <- gsub(paste0(fe, "$"), csf, file)
          if (missing(cacheId))
            cacheId <- filePathSansExt(filePathSansExt(basename(file)))
          
          sameCacheID <- checkSameCacheId(newFile)
          swapCacheFileFormat(wrappedObj = obj, cachePath = cachePath,
                              cacheId = cacheId, sameCacheID = sameCacheID, newFile = newFile,
                              drv = drv, conn = conn, verbose = verbose)
          # saveFilesInCacheFolder(obj, ,
          #                        cachePath = dirname(dirname(file)),
          #                        cacheId = )
        }
        break
      } else {
        ## Only give up once every candidate format has been tried. Stopping on
        ## the first failure made the loop single-shot, so a file readable by a
        ## later format in `csfs` was reported as unreadable.
        if (is.null(firstErr)) firstErr <- obj # the error for the file's own format
        if (csf %in% tail(csfs, 1))
          stop(firstErr) # this will be caught by most outer calls to loadFile
      }
    }
    # obj <- qs2::qs_read(file = file[isQsAny], nthreads = getOption("reproducible.nThreads", 1))
  } else {
    suppressWarningsSpecific(falseWarnings = "\\'package:stats\\' may not be available when loading",
                             obj <- readRDS(file = file[!isQsAny])
    )
  }

  obj
}

saveFilesInCacheFolder <- function(obj, fts, cachePath, cacheId,
                                   cacheSaveFormat = getOption("reproducible.cacheSaveFormat")) {

  if (missing(fts)) {
    fts <- CacheStoredFile(cachePath, cacheId = cacheId, obj = obj, cacheSaveFormat = cacheSaveFormat) # adds prefix
  }
  ## Unset (NULL) cacheSaveFormat: the path was resolved from what is on disk, so
  ## its extension is the format. Without this, a .qs2 path was written by saveRDS().
  if (is.null(cacheSaveFormat))
    cacheSaveFormat <- fileExt(fts[1])

  fsOther <- numeric()
  if (length(fts) > 1) {
    ftsOther <- fts[-1]
    fnsExtras <- filenamesWithSidecars(obj)

    fnsExtrasBase <- basename(fnsExtras)
    ftsOtherBase <- gsub(paste0(cacheId, "_"), "", basename(ftsOther))
    fnsExtras <- fnsExtras[match(ftsOtherBase, fnsExtrasBase)]

    # ftsOther <- filenameInCacheWPrefix(ftsOther, cacheId, relative = FALSE) # already done in CacheStoredFile
    # ftsOther <- .prefix(ftsOther, prefixCacheId(cacheId)) # makes it unique in the cache

    hardLinkOrCopy(fnsExtras, ftsOther, verbose = -2)
    fsOther <- sum(file.size(ftsOther))
    fts <- fts[1]
  }
  if (isTRUE(cacheSaveFormat %in% c(.qsFormat, .qs2Format))) {
    .requireNamespace(.qs2Format, stopOnFALSE = TRUE)
    for (attempt in 1) {
      # During transition from qs to qs2; the user should not be able to save in qs, so
      #  use a hidden option; otherwise developers can still use it for testing
      formatToUse <- getOption("reproducible.qsFormat", .qs2Format) # force qs2
      if (formatToUse %in% .qsFormat)
        .requireNamespace(.qsFormat, stopOnFALSE = TRUE)
      funSave <- .fileExtsKnown()[["saveFun"]][.fileExtsKnown()[["extension"]] == formatToUse]
      funSave <- eval(parse(text = funSave))
      saveViaTemp(obj, fts, nthreads = getOption("reproducible.nThreads", 1), writer = funSave)
      # if (is(fs, "try-error")) browser()
      # fs <- file.size(fts)
    }
  } else {
    suppressWarningsSpecific(falseWarnings = "\\'package:stats\\' may not be available when loading",
                             saveViaTemp(obj, fts, writer = saveRDS)
    )
  }
  fs <- sum(file.size(fts))
  fs <- sum(fs, fsOther)


  fs
}

CacheDBFileSingle <- function(cachePath, cacheId,
                              cacheSaveFormat = getOption("reproducible.cacheSaveFormat")) {
  ## Same "unset means discover on disk" translation as CacheStoredFile(); this is
  ## the non-DBI-backend metadata file, which is named with the same cacheSaveFormat
  ## suffix as the object storage file it describes.
  if (is.null(cacheSaveFormat)) cacheSaveFormat <- "check"
  fullSuff <- CacheDBFileSingleExt(cacheSaveFormat = cacheSaveFormat)
  if (any(cacheSaveFormat %in% "check")) {
    cacheSaveFormat <- formatCheck(cachePath,
                                   paste0(cacheId, gsub("\\.$*", "", suffixMultipleDBFiles())),
                                   cacheSaveFormat = cacheSaveFormat)
    if (!is.null(cacheSaveFormat)) {
      fullSuff <- CacheDBFileSingleExt(cacheSaveFormat)
    }
  }
  out <- file.path(CacheStorageDir(cachePath), paste0(cacheId, fullSuff))
  out
}

CacheDBFileSingleExt <- function(cacheSaveFormat = getOption("reproducible.cacheSaveFormat")) {
  ## A handful of callers use this directly (as a grep pattern, or to build a
  ## path) without going through CacheDBFileSingle()'s "check" discovery; keep
  ## their pre-existing behaviour (assume rds) when the option is unset.
  if (is.null(cacheSaveFormat)) cacheSaveFormat <- .rdsFormat
  paste0(suffixMultipleDBFiles(), cacheSaveFormat)
}

suffixMultipleDBFiles <- function() {
  ".dbFile."
}

suffixLockFile <- function() ".lock"

onlyStorageFiles <- function(files, cacheId, cachePath) {
  ## `cachePath` is required, and is deliberately NOT defaulted to
  ## getOption("reproducible.cachePath"): that option is unset whenever the
  ## caller passes cachePath= straight to Cache(), and CacheStoredFile() then
  ## returns character(0). The pattern became the literal
  ## "character(0)|character(0)|character(0)", matched nothing, and
  ## checkSameCacheId() returned nothing -- so the changed-cacheSaveFormat
  ## recovery never fired and the entire cache silently re-computed. Requiring
  ## the argument makes that failure impossible to reintroduce. See
  ## test-cacheSaveFormatSwitch.R.
  ##
  ## CacheStoredFile() is used rather than pasting the names together, so this
  ## follows automatically if the storage naming convention ever changes.
  shouldBeFiles <- unname(vapply(.cacheSaveFormats, function(form)
    basename(CacheStoredFile(cachePath = cachePath, cacheId = cacheId,
                             cacheSaveFormat = form, readOnly = TRUE)),
    FUN.VALUE = character(1)))
  grep(paste(shouldBeFiles, collapse = "|"), files, value = TRUE)
}

formatCheck <- function(cachePath, cacheId, cacheSaveFormat = getOption("reproducible.cacheSaveFormat")) {

  for (ci in .cacheSaveFormats) {
    ff <- CacheStoredFile(cachePath, cacheId, cacheSaveFormat = ci, readOnly = TRUE)
    if (isTRUE(file.exists(ff))) {
      newFormat <- ci
      break
    }
  }
  if (exists("newFormat", inherits = FALSE)) {
    cacheSaveFormat <- newFormat
  } else if (is.null(cacheSaveFormat) || identical(cacheSaveFormat, "check")) {
    # no file: possibly deleted inadvertently, or another process has not finished writing it.
    # NULL is an unset option (as in a fresh subprocess); `NULL == "check"` is logical(0), and if() errors
    # nothing found on disk -- this is a new entry being saved, so a concrete
    # format is needed; fall back to rds if the user hasn't chosen one.
    cacheSaveFormat <- getOption("reproducible.cacheSaveFormat", .rdsFormat)
  }

  # altFile <- dir(dirname(CacheStoredFile(cachePath, cacheId)), pattern = cacheId)
  # altFile <- onlyStorageFiles(altFile, cacheId)
  # if (length(altFile)) {
  #   cacheSaveFormat <- tools::file_ext(altFile)
  # } else if (cacheSaveFormat == "check") {
  #   cacheSaveFormat <- getOption("reproducible.cacheSaveFormat")
  # }
  cacheSaveFormat
}

getDrv <- function(drv = NULL) {
  if (useDBI()) {
    if (is.null(drv)) {
      if (!requireNamespace("RSQLite", quietly = TRUE)) {
        stop("Need RSQLite package when using DBI; install.packages('RSQLite')")
      }
      drv <- RSQLite::SQLite()
    }
  } else {
    drv <- NULL
  }
  drv
}

saveDBFileSingle <- function(dt, cachePath, cacheId,
                             cacheSaveFormat = getOption("reproducible.cacheSaveFormat")) {
  dtFile <- CacheDBFileSingle(cachePath = cachePath, cacheId = cacheId, cacheSaveFormat = cacheSaveFormat)
  withLockFile(CacheTagLockFile(cachePath, cacheId),
               saveFilesInCacheFolder(dt, dtFile, cachePath = cachePath, cacheId = cacheId,
                                      cacheSaveFormat = cacheSaveFormat))
  dtFile
}

convertDBbackendIfIncorrect <- function(cachePath, drv, conn,
                                        cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                                        verbose = getOption("reproducible.verbose")) {
  origDrv <- getDrv(drv)
  origDBI <- useDBI(verbose = -1)
  newDBI <- useDBI(!origDBI, verbose = -1) # switch to the other
  if (!identical(newDBI, origDBI)) { # if they are same, then DBI is not installed; not point proceeding
    on.exit(suppressMessages(useDBI(origDBI, verbose = -1)))
    drv <- getDrv(drv) # This will return the DBI driver, if it is installed, regardless of drv
    DBFileWrong <- CacheDBFile(cachePath, drv, conn)
    if (file.exists(DBFileWrong)) {
      sc <- showCache(cachePath, drv = drv, conn = conn, verbose = -2)
      if (NROW(sc)) {
        messageCache("This cache repository previously was using a ",
          messConvert()[[as.character(useDBI())]], ".\n",
          "User has requested to change this using ",
          "e.g., `useDBI(", useDBI(), ")`. Converting now ...",
          verbose = verbose, verboseLevel = 1
        )
        if (isTRUE(origDBI)) { # using DBI --> convert all data to a DBI database
          suppressMessages(useDBI(origDBI))
          .createCache(cachePath, drv = origDrv, conn = conn)
          Map(tv = sc$tagValue, tk = sc$tagKey, oh = sc$cacheId, function(tv, tk, oh) {
            .addTagsRepo(
              cacheId = oh, cachePath = cachePath,
              tagKey = tk, tagValue = tv,
              cacheSaveFormat = cacheSaveFormat, drv = origDrv, conn = conn
            )
          })
          unlink(CacheDBFiles(cachePath))
        } else { # using multifile DB --> convert all data to multi-file backend
          singles <- split(sc, by = "cacheId")
          Map(dt = singles, ci = names(singles), function(dt, ci) {
            saveDBFileSingle(dt, cachePath = cachePath, cacheId = ci, cacheSaveFormat = cacheSaveFormat)
          })
        }
        messageCache("... Done!", verbose = verbose, verboseLevel = 1)
      }
      unlink(DBFileWrong)
    }
  }
}

messConvert <- function() {
  list(
    `TRUE` = c("multi-file backend"),
    `FALSE` = c("DBI backend")
  )
}

CacheDBFiles <- function(cachePath = getOption("reproducible.cachePath")) {
  ext <- CacheDBFileSingleExt()
  dtFiles <- dir(CacheStorageDir(cachePath), pattern = ext, full.names = TRUE)
  dtFiles
}

memoiseEnv <- function(cachePath, envir = .GlobalEnv) {
  memPersist <- isTRUE(getOption("reproducible.memoisePersist", NULL))
  if (memPersist) {
    obj <- paste0(".reproducibleMemoise_", cachePath)
    if (!exists(obj, envir = envir))
      assign(obj, new.env(parent = emptyenv()), envir = envir)
    memEnv <- get(obj, envir = envir, inherits = FALSE)
  } else {
    if (is.null(.pkgEnv[[cachePath]])) {
      .pkgEnv[[cachePath]] <- new.env(parent = emptyenv())
    }
    memEnv <- .pkgEnv[[cachePath]]
  }
  memEnv
}

## The one write of a memoised entry. makeMemoisable() takes a snapshot, so a caller that modifies
## its result by reference (a data.table, a simList's environment) cannot change the memoised copy.
## `obj` is the wrapped object (as saved to, or read from, disk): its file-backed parts point at the
## cache's own files, so memoising writes nothing; memoiseGet() unwraps.
memoiseAssign <- function(cacheId, obj, cachePath) {
  assign(cacheId, makeMemoisable(obj), envir = memoiseEnv(cachePath))
}

## The one read of a memoised entry.
memoiseGet <- function(cacheId, cachePath, drv = getDrv(getOption("reproducible.drv", NULL)),
                       conn = getOption("reproducible.conn", NULL)) {
  .unwrap(unmakeMemoisable(get(cacheId, envir = memoiseEnv(cachePath))),
          filebackedPath = cachePath, cacheId = cacheId, drv = drv, conn = conn)
}


otherFunctions <- "otherFunctions"

#' Evaluate whether a cacheId is memoised
#'
#' Intended for internal use. Exported so other packages can use this function.
#'
#' @inheritParams Cache
#' @return A logical, length 1 indicating whether the `cacheId` is memoised.
#'
#' @export
.isMemoised <- function(cacheId, cachePath = getOption("reproducible.cachePath")) {
  isMemoised <- NA
  if (isTRUE(getOption("reproducible.useMemoise"))) {
    isMemoised <- exists(cacheId, envir = memoiseEnv(cachePath))
  }
  isMemoised
}



metadataDT <- function(cacheId, tagKey, tagValue) {
  data.table(
    "cacheId" = cacheId, "tagKey" = as.character(tagKey),
    "tagValue" = tagValue, "createdDate" = as.character(Sys.time())
  )
}


loadFromCacheSwitchFormat <- function(f, verbose, cachePath, fullCacheTableForObj, cacheId, preDigest, drv, conn) {
  obj <- NULL
  if (!all(file.exists(f))) {
    sameCacheID <- checkSameCacheId(f)
    # sameCacheID <- dir(dirname(f), pattern = filePathSansExt(basename(f)))
    # if (!useDBI() || length(sameCacheID) > 1) {
    #   sameCacheID <- onlyStorageFiles(sameCacheID)
    # }

    if (length(sameCacheID)) {
      # if (!identical(.whereInStack("sim"), .GlobalEnv)) {
      #   cacheSaveFormat <- setdiff(c(.rdsFormat, .qsFormat), cacheSaveFormat)
      #   message("User tried to change options('reproducible.cacheSaveFormat') for an ",
      #           "existing cache, while using a simList. ",
      #           "This currently does not work. Keeping the ",
      #           "option at: ", cacheSaveFormat)
      #   next
      # }

      # messageCache(.message$changingFormat(prevFile = sameCacheID, newFile = f),
      #              verbose = verbose)
      # #messageCache("     (Changing cacheSaveFormat of Cache entry from ", fileExt(sameCacheID), " to ",
      #             fileExt(f), ")",
      obj <- loadFromCache(
        cachePath = cachePath, fullCacheTableForObj = fullCacheTableForObj,
        cacheId = cacheId,
        cacheSaveFormat = fileExt(sameCacheID),
        preDigest = preDigest,
        verbose = verbose
      )

      obj2 <- .wrap(obj, filebackedPath = cachePath, drv = drv, conn = conn, cacheId = cacheId)
      swapCacheFileFormat(wrappedObj = obj2, cachePath = cachePath, drv = drv, conn = conn,
                          cacheId = cacheId, sameCacheID = sameCacheID, newFile = f, verbose = verbose)
      # fs <- saveToCache(
      #   obj = obj2, cachePath = cachePath, drv = drv, conn = conn,
      #   cacheId = cacheId
      # )
      # rmFromCache(
      #   cachePath = cachePath, cacheId = cacheId, drv = drv, conn = conn,
      #   cacheSaveFormat = fileExt(sameCacheID)
      # )
    }
  }
  return(obj)
}

checkSameCacheId <- function(f) {
  cacheId <- filePathSansExt(basename(f))
  ## the entry's files in any save format, by name: dir(pattern = cacheId) read every name in the
  ## storage dir, ~1 s per Cache() miss in a 1M-file cache
  candidates <- paste0(cacheId, c(".", suffixMultipleDBFiles()), rep(.cacheSaveFormats, each = 2))
  sameCacheID <- sort(candidates[file.exists(file.path(dirname(f), candidates))])
  if (!useDBI() && length(sameCacheID)) { # a lone `.dbFile` is not a stored object
    ## dirname(f) is the storage dir (cacheOutputs/), so its parent is the
    ## cachePath. Derived from `f` rather than from the option, which is unset
    ## when the caller passed cachePath= directly.
    sameCacheID <- onlyStorageFiles(sameCacheID, cacheId,
                                    cachePath = dirname(dirname(f)))
  }
  sameCacheID
}

swapCacheFileFormat <- function(wrappedObj, cachePath, drv, conn, cacheId, sameCacheID,
                                userTags, newFile, verbose) {
  messageCache(.message$changingFormat(prevFile = sameCacheID, newFile = newFile),
               verbose = verbose)

  ## Callers (e.g., loadFromCacheSwitchFormat()) do not always pass userTags,
  ## which used to mean saveToCache() re-saved the entry under the single tag
  ## "otherFunctions" and this function then deleted the old entry -- losing
  ## the entry's real tags (function, preDigest, accessed, userTags, etc).
  ## Carry over the existing tags of the entry being swapped when the caller
  ## did not already supply userTags of its own.
  if (missing(userTags)) {
    oldTags <- showCacheFast(cacheId = cacheId, cachePath = cachePath,
                             drv = drv, conn = conn, verbose = verbose)
    if (NROW(oldTags))
      userTags <- paste0(oldTags$tagKey, ":", oldTags$tagValue)
  }

  if (useDBI()) {
    ## The DBI backend keeps one shared row set per cacheId, with no
    ## cacheSaveFormat column to scope a DELETE by (unlike the file-backed
    ## backend's per-cacheId `.dbFile.<ext>`). rmFromCache() there deletes every
    ## row for cacheId. Doing that after saveToCache() (the order used below for
    ## the file-backed backend) would delete the rows just inserted, losing the
    ## entry outright. Remove the old entry first so only the new rows remain.
    rmFromCache(
      cachePath = cachePath, cacheId = cacheId, drv = drv, conn = conn,
      cacheSaveFormat = fileExt(sameCacheID)
    )
    fs <- saveToCache(
      obj = wrappedObj, cachePath = cachePath,
      userTags = userTags, drv = drv, conn = conn,
      cacheId = cacheId, cacheSaveFormat = fileExt(newFile)
    )
  } else {
    fs <- saveToCache(
      obj = wrappedObj, cachePath = cachePath,
      userTags = userTags, drv = drv, conn = conn,
      cacheId = cacheId, cacheSaveFormat = fileExt(newFile)
    )
    rmFromCache(
      cachePath = cachePath, cacheId = cacheId, drv = drv, conn = conn,
      cacheSaveFormat = fileExt(sameCacheID)
    )
  }
}


dbDisconnectAll <- function(conn) {
  if (useDBI()) {
    if (!is.null(conn)) {
      suppressWarnings({
      if (is(conn, "list"))
        lapply(conn, DBI::dbDisconnect)
      else
        DBI::dbDisconnect(conn)
      })
    }
  }
}


.cacheSaveFormats <- c("qs2", "rds", "qs")
.qs2Format <- grep("qs2$", .cacheSaveFormats, value = TRUE, ignore.case = TRUE)
.qsFormat <- grep("qs$", .cacheSaveFormats, value = TRUE, ignore.case = TRUE)
.rdsFormat <- grep("rds$", .cacheSaveFormats, value = TRUE, ignore.case = TRUE)

#' Does an object use a pointer?
#'
#' @param x an object
#'
#' @return logical
#'
#' @examples
#' usesPointer(1:10) # FALSE for an ordinary vector
#'
#' @export
usesPointer <- function(x) {
  UseMethod("usesPointer", x)
}

#' @export
usesPointer.default <- function(x) {
  xState <- FALSE
  if (.isSpatRaster(x))
    if (requireNamespace("terra")) {
      xState <- any(terra::inMemory(x))
    }
  xState
}

#' @export
usesPointer.list <- function(x) {
  lapply(x, usesPointer)
}

#' @export
usesPointer.environment <- function(x) {
  x <- as.list(x, all.names = TRUE)
  usesPointer(x)
}



