## Reading from and writing to a cache repository: lookup, load, save, locking,
## DB connections, and the glue to the cloud backend.


check_and_get_cached_copy <- function(detailed_key, cachePaths, cache_file, functionName,
                                      func, useCache, useCloud, cloudFolderID, gdriveLs,
                                      full_call, outputObjects,
                                      cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                                      .cacheChaining = getOption("reproducible.cacheChaining", FALSE),
                                      drv, conn, envir = parent.frame(), verbose, readOnly = FALSE) {
  cache_key <- detailed_key$key
  # Check if the result is already cached
  connOrig <- conn
  conns <- conn
  if (!is.null(conn) && !is.list(conns)) {
    conns <- list(conn)
    names(conns) <- cachePaths
  }

  for (cachePath in cachePaths) {
    cache_file <- CacheStoredFile(cachePath, cache_key, cacheSaveFormat = cacheSaveFormat, readOnly = TRUE)
    cacheFileExists <- file.exists(cache_file) # could be length >1
    if (useDBI()) {
      inReposPoss <- searchInRepos(cachePath,
                                   outputHash = cache_key,
                                   drv = drv, conn = conns[[cachePath]]
      )
      if (cachePath == cachePaths[[1]] || NROW(inReposPoss$isInRepo)) {
        # keep important parts if it is first one, or if it has the object in the cacheRepo
        # inRepos <- inReposPoss
        conn <- conns[[cachePath]] # keep it as a list so places where it needs the name work
        if (is.null(connOrig)) # don't disconnect if conn was user passed
          # if this is >1st cachePath, then the db will already be disconnected; suppressWarnings
          on.exit2(suppressWarnings(DBI::dbDisconnect(conn)), envir = envir)

        shownCache <- inReposPoss$fullCacheTableForObj
        if (NROW(inReposPoss$isInRepo)) {
          break
        }
        if (cachePath == tail(cachePaths, 1)) { # if it is the last or only cachePath, then end
          ret <- .returnNothing
          attr(ret, ".Cache")$conn <- conn
          return(invisible(ret))
        }

        # this disconnect won't happen if user passed just one conn because already returned/break from this loop
        DBI::dbDisconnect(conn) # try next cachePath -- disconnect previous;
      }
    } else {
      shownCache <- NULL
      if (isTRUE(cacheFileExists))
        break
    }
  }

  # Check if it was saved with other CacheSaveFormat
  changedSaveFormat <- FALSE
  if (sum(cacheFileExists) == 0) { # if it doesn't exist; could be changed backend or not in Cache
    sameCacheID <- checkSameCacheId(cache_file)
    if (length(sameCacheID) > 0) {
      changedSaveFormat <- TRUE
      cacheFileExists <- TRUE
      cache_file_orig <- cache_file
      cache_file <- file.path(dirname(cache_file), sameCacheID)
    }
  }

  if (sum(cacheFileExists)) {
    output <- loadFromDiskOrMemoise(fromMemoise = FALSE, useCache, useCloud,
                                    cloudFolderID = cloudFolderID, gdriveLs = gdriveLs,
                                    cachePath = cachePath,
                                    detailed_key, functionName, cache_file = cache_file,
                                    changedSaveFormat = changedSaveFormat, sameCacheID,
                                    cache_file_orig, func, shownCache = shownCache,
                                    full_call = full_call,
                                    outputObjects = outputObjects,
                                    cacheSaveFormat = cacheSaveFormat,
                                    .cacheChaining = .cacheChaining,
                                    drv = drv, conn = conn, verbose = verbose, readOnly = readOnly)
    return(output)

  }
  invisible(.returnNothing)
}


check_and_get_memoised_copy <- function(detailed_key, cachePaths, functionName, func,
                                        useCache, useCloud, cloudFolderID, gdriveLs,
                                        full_call, outputObjects,
                                        cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                                        .cacheChaining = getOption("reproducible.cacheChaining", FALSE),
                                        drv, conn, verbose) {
  cache_key <- detailed_key$key
  if (getOption("reproducible.useMemoise", FALSE)) {
    for (cachePath in cachePaths) {
      cache_key_in_memoiseEnv <- exists(cache_key, envir = memoiseEnv(cachePath), inherits = FALSE)
      if (isTRUE(cache_key_in_memoiseEnv))
        break
    }

    if (cache_key_in_memoiseEnv) {
      output <- loadFromDiskOrMemoise(fromMemoise = TRUE, useCache = useCache, useCloud = useCloud,
                                      cloudFolderID = cloudFolderID, gdriveLs = gdriveLs,
                                      cachePath = cachePath, detailed_key = detailed_key,
                                      functionName = functionName, func = func,
                                      full_call = full_call,
                                      changedSaveFormat = FALSE,
                                      outputObjects = outputObjects,
                                      cacheSaveFormat = cacheSaveFormat,
                                      .cacheChaining = .cacheChaining,
                                      drv = drv, conn = conn, verbose = verbose,
                                      )
      return(output)
    }
  } else {
    # If useMemoise gets turned off, it needs to be emptied or there will be stale entries.
    # Preserve the "shownCache" binding -- it holds the showCache memoised
    # data.table and the async-spawn job table; both are independent of
    # useMemoise and clearing them would defeat the lazy async pre-populate
    # mechanism (jobs would be re-spawned on every Cache() call).
    me <- memoiseEnv(cachePaths[[1]])
    le <- setdiff(ls(me), "shownCache")
    if (length(le))
      rm(list = le, envir = me)
  }
  return(invisible(.returnNothing))
}


releaseLockFile <- function(locked) {
  ## A shared lock is not removed while other readers hold the same file: a newcomer making a new file
  ## at the path would hold "the" exclusive lock together with them.
  ## The fcntl lock protects the critical section, not the file's existence. Deleting the file is
  ## only safe if every waiter notices it is gone: .lockFile() checks, after acquiring, that the file it
  ## locked is still the one at the path, and .unlockFile(remove = TRUE) deletes the file before releasing.
  ## Without that, a waiter on the deleted file and a newcomer on a new file at the same path would both
  ## hold "the" lock. So the file is deleted unless reproducible.lockFileRemove is FALSE (set it while
  ## older reproducible, whose filelock does not check, share the cache); then it is kept, as before,
  ## and one empty lock file per cache entry accumulates.
  remove <- isTRUE(getOption("reproducible.lockFileRemove", TRUE))
  if (!isTRUE(attr(locked, "shared"))) {
    .unlockFile(locked, remove = remove)
  } else {
    .unlockFile(locked)
    ## The last reader to let go removes the file: an exclusive lock taken without waiting succeeds only
    ## when no other process holds the file, and it is then removed as above. If another reader or a
    ## writer has it, the attempt fails (no fd is left open) and whoever releases last removes it. If this
    ## process still holds it (a nested call), the attempt only counts that lock, or errors for a shared one.
    if (remove) {
      ex <- tryCatch(.lockFile(locked[[2]], exclusive = TRUE, timeout = 0), error = function(e) NULL)
      if (!is.null(ex)) .unlockFile(ex, remove = TRUE)
    }
  }
}


#' @importFrom stats runif
## Taken for BOTH backends. The lock serializes *callers* around
## "is it cached? -> compute -> store"; SQLite's own locking (WAL plus
## busy_timeout, set in createConns()) keeps the *database* consistent. Those are
## different jobs: the function call happens between two independent database
## operations, and no transaction spans them, so SQLite cannot deduplicate a
## computation no matter how it is configured. While this was inside
## `if (!useDBI())`, the DBI backend had no protection at all and two workers
## reaching the same cold key both computed it.
##
## No deadlock is possible: there are no transactions in this package, so a
## database lock is only ever held for the duration of one statement and never
## across an acquisition of this lock. Every caller therefore takes this lock
## first and any database lock second, which is a single consistent ordering.
lockFile <- function(cachePath, cache_key,
                     envir   = parent.frame(),
                     verbose = getOption("reproducible.verbose"),
                     exclusive = TRUE) {
  locked <- acquireLockFile(file.path(CacheStorageDir(cachePath), paste0(cache_key, suffixLockFile())),
                            verbose = verbose, exclusive = exclusive)
  # Ensure release when the *outer* scope exits
  on.exit2(releaseLockFile(locked), envir = envir)
  locked
}

## The one lock primitive: lockFile(), withLockFile() and .withStashLock() all lock through it.
## Waits for any other process holding `lock_path`; returns NULL only if `timeout` (ms) passes first.
## A lock this process already holds is not waited on: .lockFile() counts it, and the inner release
## does not free the outer lock. `exclusive = FALSE` takes a shared lock: any number of processes
## hold one together, and an exclusive lock waits for all of them (and they for it).
acquireLockFile <- function(lock_path, timeout = Inf, verbose = getOption("reproducible.verbose"),
                            exclusive = TRUE) {
  dir.create(dirname(lock_path), showWarnings = FALSE, recursive = TRUE)

  ## Outcomes from .lockFile():
  ##   NULL   — contention; wait on the lock and retry
  ##   EMFILE — process near fd limit from other sources; gc + small sleep
  ##   EACCES — stale file owned by another user; remove and retry
  ##   EDEADLK — "Resource deadlock avoided": GPFS sometimes reports it to a waiter in no
  ##            cycle (the holder was waiting on another lock, no lock-order inversion);
  ##            treated as contention
  ##   other  — unexpected; re-throw immediately
  ##
  ## Note: CRAN filelock 1.0.3 leaked one fd on every failed attempt (close() missing on the NULL,
  ## timeout and error paths in C; r-lib/filelock#58). .lockFile() has that fixed, so these retries are safe.

  locked          <- NULL
  waiting         <- FALSE
  emfile_attempts <- 0L
  deadlockSeen    <- FALSE
  started         <- Sys.time()

  repeat {
    ## The first attempt does not wait, so the message below is given before any wait. Later attempts
    ## wait on the lock itself rather than sleeping, so it is taken as soon as it is released.
    locked <- tryCatch(
      .lockFile(lock_path, exclusive = exclusive, timeout = if (waiting) 2500L else 0L),
      error = function(e) {
        msg <- conditionMessage(e)
        if (grepl("Resource deadlock avoided", msg, fixed = TRUE)) {
          if (!deadlockSeen) {
            deadlockSeen <<- TRUE
            messageCache("The file system reported a deadlock on ", lock_path,
                         " (spurious on some network file systems); waiting...",
                         verbose = verbose + 1)
          }
          Sys.sleep(runif(1L, 0.05, 0.2)) # the error returns at once; do not spin
          return(NULL)
        }
        if (!grepl("(Cannot|Can.t) open lock file", msg)) stop(e) # CRAN filelock 1.0.3 said "Cannot"; .lockFile() says "Can't"

        if (grepl("Too many open files", msg, fixed = TRUE)) {
          emfile_attempts <<- emfile_attempts + 1L
          if (emfile_attempts > 10L)
            stop("Persistent 'Too many open files' acquiring lock: ", lock_path,
                 "\nRaise ulimit -n or report an fd-leak bug",
                 call. = FALSE)
          gc(FALSE)
          Sys.sleep(runif(1L, 0.1, 0.3) * emfile_attempts)
          return(NULL)
        }

        ## EACCES or similar — remove stale file and retry
        removed <- suppressWarnings(file.remove(lock_path))
        if (!isTRUE(removed))
          stop("Cannot open lock file and cannot remove it.\n",
               "Manually delete (may need sudo): ", lock_path, "\n",
               "Original error: ", msg, call. = FALSE)
        messageCache("Lock file not accessible; removed and retrying",
                     verbose = verbose + 1)
        dir.create(dirname(lock_path), showWarnings = FALSE, recursive = TRUE)
        return(NULL)
      }
    )

    if (!is.null(locked)) break
    if (as.numeric(difftime(Sys.time(), started, units = "secs")) * 1000 >= timeout) return(NULL)

    if (!waiting) {
      waiting <- TRUE
      messageCache(
        "The file (", lock_path, ") is locked due to a concurrent process; waiting...",
        "\nTo diagnose the holding process (works on Linux/macOS):",
        "\n  system(\"fuser '", lock_path, "'\")",
        "\n  system(\"lsof '", lock_path, "'\")",
        "\nOn a network filesystem (NFS/CIFS), unlink() will NOT remove the file while",
        "\na process holds it open -- kill the holding process first, then the lock releases.",
        "\nIf no process is found (stale lock on a local filesystem), then delete the lockfile:",
        "\n  unlink('", lock_path, "', force = TRUE)",
        verbose = verbose + 2
      )
    }
  }

  if (waiting)
    messageCache("  ... ", lock_path, " released, continuing ... ", verbose = verbose + 2)
  if (!exclusive) attr(locked, "shared") <- TRUE
  locked
}

## Evaluate `expr` holding the lock on `lock_path`; it is released when this returns.
## `exclusive = FALSE` is for `expr` that only reads: any number of readers hold the lock together.
withLockFile <- function(lock_path, expr, verbose = getOption("reproducible.verbose"), exclusive = TRUE) {
  locked <- acquireLockFile(lock_path, verbose = verbose, exclusive = exclusive)
  on.exit(releaseLockFile(locked), add = TRUE)
  force(expr)
}

## A cache entry's tag file (file backend) is rewritten whole by every tag change -- read, modify,
## save -- so every rewrite holds this lock, or two processes changing one entry's tags could lose a
## change. It is not the entry's own lock (`<cacheId>.lock`), which Cache() holds for its whole call,
## computation included: a process computing entry X that writes a tag on entry Y, while another
## computing Y writes a tag on X, would each wait on the other. This one is held only for the rewrite,
## and no other lock is taken inside it.
CacheTagLockFile <- function(cachePath, cacheId) {
  file.path(CacheStorageDir(cachePath), paste0(cacheId, ".tags", suffixLockFile()))
}


#' Fold cloud cache metadata into a local `showCache` result for `showSimilar`
#'
#' Restricts the cloud-sourced metadata (from [showCacheCloud()]) to the same
#' function as the current call, then `rbind`s it onto the local `shownCache`,
#' de-duplicating on `cacheId`/`tagKey`/`tagValue`. Pure (no I/O) so the merge
#' behaviour can be tested without Google Drive.
#'
#' @param shownCache   The local [showCache()] `data.table`.
#' @param cloudShown   The cloud metadata `data.table` from [showCacheCloud()].
#' @param .functionName The function name to keep from `cloudShown` (or `NULL` for all).
#' @return A combined cache `data.table`.
#' @keywords internal
mergeShownCacheCloud <- function(shownCache, cloudShown, .functionName = NULL) {
  if (is.null(cloudShown) || NROW(cloudShown) == 0)
    return(shownCache)
  if (!is.null(.functionName))
    cloudShown <- cloudShown[cloudShown[tagKey %in% "function" & tagValue %in% .functionName,
                                        "cacheId", with = FALSE], on = "cacheId", nomatch = NULL]
  if (NROW(cloudShown) == 0)
    return(shownCache)
  shownCache <- rbindlist(list(shownCache, cloudShown), fill = TRUE, use.names = TRUE)
  unique(shownCache, by = c("cacheId", "tagKey", "tagValue"))
}


CacheDBFileCheckAndCreate <- function(cachePath, drv = NULL, conn = NULL, verbose) {

  convertDBbackendIfIncorrect(cachePath, drv, conn, verbose = verbose - 1)

  dbfile <- CacheDBFile(cachePath, drv = drv, conn = conn)
  if (isTRUE(!file.exists(dbfile[1])))
    file.create(dbfile[1])
  if (!useDBI()) {
    oldDBFile <- file.path(cachePath, "cache.db")
    if (isTRUE(file.exists(oldDBFile)))
      file.remove(oldDBFile)
  }
  dbfile
}


wrapSaveToCache <- function(outputFromEvaluate, metadata, cache_key, cachePath, # userTags,
                            preDigest, .functionName, outputObjects,
                            cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                            drv, conn, verbose,
                            useMemoise = getOption("reproducible.useMemoise", FALSE)) {
  cacheIdIdentical <- cache_Id_Identical(metadata, cachePath, cache_key, cacheSaveFormat = cacheSaveFormat)
  linkToCacheId <- if (!is.null(cacheIdIdentical)) filePathSansExt(basename(cacheIdIdentical))  else NULL
  outputToSave <- .wrap(outputFromEvaluate, filebackedPath = cachePath, preDigest = preDigest,
                        outputObjects = outputObjects,
                        cacheId = cache_key, verbose = verbose)
  metadata <- metadata_update(outputToSave, metadata, cache_key) # .wrap may have added tags
  userTags <- paste0(metadata$tagKey, ":", metadata$tagValue)
  fs <- saveToCache(cachePath = cachePath, # drv = NULL, conn = NULL,
                    obj = outputToSave, verbose = verbose, # cache_file[1],
                    userTags = userTags, linkToCacheId = linkToCacheId,
                    cacheSaveFormat = cacheSaveFormat,
                    drv = drv, conn = conn,
                    cacheId = cache_key)
  .resultHashIndexSet(cachePath, metadata, cache_key)
  .message$Saved(cachePath, cache_key, functionName = .functionName,
                 cacheSaveFormat = cacheSaveFormat, verbose = verbose)
  ## The memoised entry is the wrapped object, as saved: its file-backed parts point at the cache's
  ## own files, which never change, so memoising writes nothing and a memoise hit restores files the
  ## way a disk hit does (memoiseGet() unwraps). Memoising the unwrapped result copied every
  ## file-backed raster beside its original (Copy()), which two processes sharing a folder then
  ## overwrote in each other.
  if (isTRUE(useMemoise)) {
    memoiseAssign(cache_key, outputToSave, cachePath)
  }
  return(metadata)
}


doSaveToCache <- function(outputFromEvaluate, metadata, cachePaths, callList, # func,
                          .objects, length, algo, quick, classOptions,
                          cache_file, userTags, # .functionName,
                          debugCache,
                          detailed_key, # func_call,
                          outputObjects,
                          useCloud, cloudFolderID, gdriveLs,
                          cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                          drv, conn, useMemoise = getOption("reproducible.useMemoise", FALSE),
                          .cacheChaining = getOption("reproducible.cacheChaining", FALSE),
                          verbose, timeSaveStart, timeEvaluateStart) {
  # Can't save NULL with attributes
  if (is.null(outputFromEvaluate)) outputFromEvaluate <- "NULL"

  outputFromEvaluate <- addCacheAttr(outputFromEvaluate, .CacheIsNew = TRUE, detailed_key$key, callList$func)

  outputFromEvaluate <- cacheChainingPost(detailed_key, outputFromEvaluate,
                                            attr(callList$new_call, ".Cache")[cacheChainingOuterFunctionName],
                                            cachePaths[[1]], linkToCacheId = NULL, cacheSaveFormat,
                                          .cacheChaining = .cacheChaining, drv, conn, verbose = verbose)
  metadata <- wrapSaveToCache(outputFromEvaluate, metadata, detailed_key$key, cachePaths[[1]],
                              # userTags = paste0(metadata$tagKey, ":", metadata$tagValue),
                              outputObjects = outputObjects,
                              preDigest = detailed_key$preDigest, callList$.functionName,
                              cacheSaveFormat = cacheSaveFormat, drv, conn, verbose,
                              useMemoise = useMemoise) # memoises the wrapped object it saved


  if (identical(outputFromEvaluate, "NULL")) outputFromEvaluate <- NULL

  if (isTRUE(!is.na(pmatch(debugCache, "complete"))))
    outputFromEvaluate <- .debugCache(outputFromEvaluate, detailed_key$preDigest, fullCall = callList$func_call)

  if (cloudWrite(useCloud)) {
    cloudUploadFromCache(detailed_key$key %in% filePathSansExt(gdriveLs[["name"]]), detailed_key$key,
                         cachePaths[[1]], cloudFolderID = cloudFolderID, outputFromEvaluate, verbose = verbose)
  }
  outputFromEvaluate

}


loadFromDiskOrMemoise <- function(fromMemoise = FALSE, useCache,
                                  useCloud, cloudFolderID = NULL, gdriveLs,
                                  cachePath, detailed_key,
                                  functionName,
                                  cache_file = NULL, changedSaveFormat, sameCacheID,
                                  cache_file_orig, func, shownCache = NULL,
                                  full_call, outputObjects,
                                  cacheSaveFormat = getOption("reproducible.cacheSaveFormat"),
                                  .cacheChaining = getOption("reproducible.cacheChaining", FALSE),
                                  drv, conn, verbose, readOnly = FALSE) {

  ## `readOnly = TRUE`: the caller holds only a shared lock, so nothing may be written to the entry.
  ## Where a hit would write (overwrite, a format change, restoring file-backed parts, deleting a
  ## corrupt entry), this returns `.needsExclusive` instead, and the caller calls again holding the
  ## exclusive lock.
  cache_key <- detailed_key$key
  if (identical(useCache, "overwrite")) {
    if (readOnly) return(.needsExclusive)
    clearCacheOverwrite(cachePath, cache_key, functionName, drv, conn, verbose)
    return(invisible(.returnNothing))
  } else {
    format <- if (missing(cache_file) || is.null(cache_file)) cacheSaveFormat else
      fileExt(cache_file)

    for (iii in 1:2) {
      fe <- CacheDBFileSingle(cachePath = cachePath, cacheId = cache_key,
                              cacheSaveFormat = cacheSaveFormat)
      if (useDBI()) {
        rerun <- FALSE
      } else {
        feReally <- file.exists(fe)
        if (any(feReally %in% FALSE)) {
          formatNew <- formatCheck(cachePath, cache_key, format)
          if (!identical(formatNew, cacheSaveFormat)) {
            cacheSaveFormat <- formatNew
            next
          }

        }
        # usually happens when user had memoise on before, then turned it off, then turned it back on
        danglingMemoise <- (isFALSE(any(feReally)) && fromMemoise)
        if (isTRUE(danglingMemoise)) rm(list = cache_key, envir = memoiseEnv(cachePath))
        rerun <- (!isTRUE(any(feReally)) && !fromMemoise) || danglingMemoise
        break
      }
    }

    cacheSaveFormatFail <- FALSE
    if (is.null(shownCache)) {
      # shownCache <- showCacheFast(cache_key, cachePath, dtFile = fe,
      #                                 # cacheSaveFormat = cacheSaveFormat,
      #                                 drv = drv, conn = conn)
      shownCache <- try(showCacheFast(cache_key, cachePath, dtFile = fe,
                                      # cacheSaveFormat = cacheSaveFormat,
                                      drv = drv, conn = conn),
                        silent = TRUE)
      if (is(shownCache, "try-error")) {
        if (isTRUE(any(grepl("format not detected", shownCache)))) {
          cacheSaveFormatFail <- TRUE
        } else { # e.g., change from qs to qs2
          cacheSaveFormatFail <- TRUE
        }
      }
    }

    if (isFALSE(cacheSaveFormatFail))
      .cacheMessageObjectToRetrieve(functionName, shownCache, cachePath,
                                    cacheId = cache_key, cacheSaveFormat = cacheSaveFormat, verbose = verbose)
    memoiseFail <- FALSE
    if (fromMemoise && !rerun) {
      # output <- get(cache_key, envir = memoiseEnv(cachePath))
      output <- memoiseGet(cache_key, cachePath, drv = drv, conn = conn)
      # need to update the individual files in file-backed objects from the cache; can't use memoise

      # Some objects, especially Rcpp objects can get stale; rerun if this is the case; the test with subsetting 1st element
      #   is not great, but I could not find a better one that will fail on those Rcpp fails. The problem
      #   is that the object exists, but it's inner structure is wrong
      outputTestIntegrity <- try(output[1], silent = TRUE) # This needs to be `try`, not `try2`
      fns <- Filenames(output) # previous will only get some of the failures
      memoiseFail <- dealWithCacheRecoveryErrors(memoiseFail, outputTestIntegrity, fns, cache_key, cachePath, outputObjects)
      # if (isTRUE(is(outputTestIntegrity, "try-error")) || isTRUE(is(fns, "try-error"))) {
      #   failMsgs <- "external pointer.+not valid|NULL value passed as symbol address"
      #   if (isTRUE(any(grepl(failMsgs, outputTestIntegrity))) ||
      #       isTRUE(any(grepl(failMsgs, fns)))) {
      #     memoiseFail <- TRUE
      #     rm(list = cache_key, envir = memoiseEnv(cachePath))
      #     cache_file <- CacheStoredFile(cachePath, cache_key, readOnly = TRUE)
      #   }
      # } else {
      #   fns <- fns[nzchar(fns)]
      #   if (!is.null(fns) && length(fns) > 0) {
      #     fnsInOutputObjects <- intersect(names(fns), outputObjects)
      #     fns <- fns[fnsInOutputObjects]
      #     fnsExistBefore <- try2(file.exists(fns))
      #     fnsInCache <- file.path(CacheStorageDir(cachePath),
      #                             basename(.prefix(fns, prefixCacheId(cacheId = cache_key))))
      #     hardLinkOrCopy(fnsInCache, fns, overwrite = TRUE, verbose = FALSE)
      #     fnsExistAfter <- file.exists(fns)
      #     if (any(fnsExistAfter %in% FALSE) && isTRUE(any(fnsExistBefore != fnsExistAfter))) # this means that hardLinkOrCopy failed
      #       browser()
      #   }
      # }
    }

    if (!fromMemoise || rerun || memoiseFail || cacheSaveFormatFail) {
      obj <- if (!is.null(cache_file)) {
        # loadFile(cache_file, cacheSaveFormat = cacheSaveFormat,
        #              cacheId = cache_key, cachePath = cachePath, # in case it needs swapCacheFormat
        #              drv = drv, conn = conn, verbose = verbose)
        try(loadFile(cache_file, cacheSaveFormat = cacheSaveFormat,
                     cacheId = cache_key, cachePath = cachePath, # in case it needs swapCacheFormat
                     drv = drv, conn = conn, verbose = verbose), silent = TRUE)
      } else {
        rerun <- TRUE
      }

      if (readOnly && (isTRUE(changedSaveFormat) || rerun || is(obj, "try-error") ||
                       !isTRUE(try(length(Filenames(obj)) == 0L, silent = TRUE))))
        return(.needsExclusive)
      if (isTRUE(changedSaveFormat)) {
        swapTry <- try(swapCacheFileFormat(
          wrappedObj = obj, cachePath = cachePath, drv = drv, conn = conn,
          cacheId = cache_key, sameCacheID = sameCacheID,
          userTags = paste0(shownCache$tagKey, ":", shownCache$tagValue),
          newFile = cache_file_orig, verbose = verbose), silent = TRUE)
        cacheSaveFormat <- fileExt(cache_file_orig) # setdiff(.cacheSaveFormats, cacheSaveFormat)
        # rerun <- TRUE
      }
      ## Memoise the wrapped object, and before .unwrap(): a simList is unwrapped in place, so
      ## afterwards `obj` is no longer wrapped (which put unwrapped rasters in the memoise and made
      ## Copy() write "<name>_1" files beside the originals, 2026-09-28)
      if (getOption("reproducible.useMemoise", FALSE) && !is(obj, "try-error") && !rerun) {
        if (!exists(cache_key, envir = memoiseEnv(cachePath), inherits = FALSE)) {
          memoiseAssign(cache_key, obj, cachePath)
        }
      }
      output <- try(.unwrap(obj, filebackedPath = cachePath, cacheId = cache_key))
      if (is(obj, "try-error") || rerun || is(output, "try-error")) {
        if (exists(cache_key, envir = memoiseEnv(cachePath), inherits = FALSE))
          rm(list = cache_key, envir = memoiseEnv(cachePath))
        messageCache("It looks like the cache file is corrupt or was interrupted during write; deleting and recalculating")
        otherFiles2 <- dir(CacheStorageDir(cachePath), pattern = cache_key, full.names = TRUE)
        ## the lock files are the entry's lock, which this call holds, not part of the entry
        otherFiles2 <- grep(paste0(suffixLockFile(), "$"), otherFiles2, value = TRUE, invert = TRUE)
        if (!is(shownCache, "try-error")) {
          if (!is.null(shownCache)) {
            otherFiles <- normPath(file.path(CacheStorageDir(cachePath),
                                             shownCache[tagKey == "filesToLoad"]$tagValue))
            otherFiles2 <- c(otherFiles, otherFiles2)
          }
        }
        rmFiles <- unique(c(cache_file, otherFiles2))
        unlink(rmFiles)
        return(.returnNothing)
      }

    }

    if (cloudWrite(useCloud)) {
      cloudUploadFromCache(cache_key %in% filePathSansExt(gdriveLs[["name"]]), cache_key,
                           cachePath, cloudFolderID = cloudFolderID, output, verbose = verbose)
    }

    .cacheMessage(object = output, functionName = functionName, fromMemoise = fromMemoise, verbose = verbose)


    if (!is.null(output))
      output <- addCacheAttr(output, .CacheIsNew = FALSE, outputHash = cache_key, func)

    .addTagsRepoAccessedTime(cache_key, cachePath = cachePath, cacheSaveFormat = cacheSaveFormat)
    attr(output, ".Cache")$newCache <- FALSE

    .dotsFromCache <- as.list(attr(full_call, ".Cache")$func_call)[-1]
    # # This allows for any class specific things
    if ("object" %in% names(.dotsFromCache))
      .dotsFromCache <- .dotsFromCache[setdiff(names(.dotsFromCache), "object")]

    output <- do.call(.prepareOutput, args = append(list(object = output, cachePath),
                                                    .dotsFromCache))

    output <- cacheChainingPost(detailed_key, output,
                                attr(full_call, ".Cache")[cacheChainingOuterFunctionName],
                                cachePath, linkToCacheId = NULL, cacheSaveFormat,
                                .cacheChaining = .cacheChaining, drv, conn, verbose = verbose)

    return(output)
  }
}


## `useCloud` accepts: TRUE/FALSE/NULL, or one of "push"/"pull".
##   - TRUE  / "push": developer role -- bidirectional. Download on cloud hit;
##                     upload on miss.
##   - "pull"        : user role -- read-only. Download on cloud hit; never
##                     upload. If the local cache already has the object, the
##                     cloud is not consulted at all (the gdriveLs fetch is
##                     deferred until after the local check fails).
##   - FALSE / NULL  : cloud disabled.
## Legacy "^w"/"^r" prefix matching is retained for back-compat (e.g. "write",
## "read", "readOnly") since the contract is otherwise narrow.
cloudWrite <- function(useCloud) {
  isTRUE(useCloud) ||
    identical(useCloud, "push") ||
    isTRUE(any(grepl("^w", useCloud) %in% 1))
}


cloudWriteOrRead <- function(useCloud) {
  cloudWrite(useCloud) || cloudRead(useCloud)
}


cloudReadOnly <- function(useCloud) {
  identical(useCloud, "pull") ||
    isTRUE(any(grepl("^r", useCloud) %in% 1))
}


cloudRead <- function(useCloud) {
  cloudReadOnly(useCloud) || isTRUE(useCloud) || identical(useCloud, "push")
}


## Validate the `useCloud` argument and return it unchanged. Errors on a
## character value that is not "pull" or "push" (or a legacy ^w/^r prefix).
validateUseCloud <- function(useCloud) {
  if (is.null(useCloud) || isTRUE(useCloud) || isFALSE(useCloud))
    return(invisible(useCloud))
  if (is.character(useCloud) && length(useCloud) == 1L &&
      (useCloud %in% c("pull", "push") ||
       grepl("^[wr]", useCloud)))
    return(invisible(useCloud))
  stop("`useCloud` must be TRUE, FALSE, NULL, \"pull\", or \"push\"; got: ",
       deparse(useCloud), call. = FALSE)
}


keyInGdriveLs <- function(cache_key, gdriveLs) {
  grepl(paste0("^(", cache_key, ").+$"), gdriveLs[["name"]])
  #filePathSansExt(filePathSansExt(gdriveLs[["name"]])) %in%  # double filePathSansExt because of the .dbFile.rds
  #  cache_key
}




.dtFileMainCols <- c("cacheId", "tagKey", "tagValue", "createdDate")


#' @keywords internal

getCacheRepos <- function(cachePath, modifiedDots, verbose = getOption("reproducible.verbose", 1)) {
  if (is.null(cachePath)) {
    cachePath <- .checkCacheRepo(modifiedDots, create = TRUE, verbose = verbose)
  } else {
    if (any(!dir.exists(unlist(cachePath))))
      cachePath <- lapply(cachePath, function(repo) {
        if (!dir.exists(repo))
          repo <- checkPath(repo, create = TRUE)
        repo
      })
  }
  return(cachePath)
}



cloudFolderFromCacheRepo <- function(cachePath) {
  paste0(basename2(dirname(cachePath)), "_", basename2(cachePath))
}


searchInRepos <- function(cachePaths, outputHash, drv, conn, verbose = getOption("reproducible.verbose")) {
  dbTabNam <- NULL
  tries <- 1
  while (tries <= length(cachePaths)) {
    repo <- cachePaths[[tries]]
    if (useDBI()) {
      if (is.list(conn))
        conn <- conn[[cachePaths[1]]]
      dbTabNam <- CacheDBTableName(repo, drv = drv)

      isInRepo <- getHashFromDB(tries, conn, drv, repo, dbTabNam, outputHash)
      # if (tries > 1) {
      #   DBI::dbDisconnect(conn)
      #   conn <- dbConnectAll(drv, cachePath = repo)
      # }
      # qry <- glue::glue_sql("SELECT * FROM {DBI::SQL(glue::double_quote(dbTabName))} where \"cacheId\" = ({outputHash})",
      #   dbTabName = dbTabNam,
      #   outputHash = outputHash,
      #   .con = conn
      # )
      # res <- retry(
      #   retries = 15, exponentialDecayBase = 1.01,
      #   quote(DBI::dbSendQuery(conn, qry))
      # )
      # isInRepo <- setDT(DBI::dbFetch(res))
      # DBI::dbClearResult(res)
    } else {
      # The next line will find it whether it is qs2, rds or other; this is necessary for "change cacheSaveFormat"
      csf <- CacheStoredFile(cachePath = repo, cacheId = outputHash, cacheSaveFormat = "check")

      if (all(file.exists(csf))) {
        dtFile <- CacheDBFileSingle(cachePath = repo, cacheId = outputHash)

        if (!file.exists(dtFile)) { # check first for wrong rds vs qs2
          dtFile <- CacheDBFileSingle(cachePath = repo, cacheId = outputHash, cacheSaveFormat = "check")
          fe <- file.exists(dtFile)
          if (isTRUE(!(fe))) { # still doesn't == means it is broken state
            warning(
              "The Cache file exists for ", outputHash, ", but there is no database entry for it; removing ",
              "the file and rerunning the call"
            )
            unlink(csf)
            dtFile <- NULL
          } else if (length(fe) > 1) { # has both the qs2 and rds dbFile
            stop(
              "Internal error: found both a qs2 and rds cache database file for ",
              outputHash, " in ", repo, ". Please report this at ",
              "https://github.com/PredictiveEcology/reproducible/issues"
            )
          }
        }

        isInRepo <- if (!is.null(dtFile)) {
          loadFile(dtFile,
                   cacheId = outputHash, cachePath = repo, # in case it needs swapCacheFormat
                   drv = drv, conn = conn, verbose = verbose)
        } else {
          NULL
        }
      } else {
        isInRepo <- data.table::copy(.emptyCacheTable)
      }
    }
    fullCacheTableForObj <- isInRepo
    if (NROW(isInRepo) > 1) isInRepo <- isInRepo[NROW(isInRepo), ]
    if (NROW(isInRepo) > 0) {
      # browser(expr = exists("._Cache_4"))
      cachePath <- repo
      break
    }
    tries <- tries + 1
  }
  list(
    isInRepo = isInRepo, dbTabName = dbTabNam, fullCacheTableForObj = fullCacheTableForObj,
    cachePath = repo
  )
}



addCacheAttr <- function(output, .CacheIsNew, outputHash, FUN) {
  output <- .setSubAttrInList(output, ".Cache", "newCache", .CacheIsNew)
  attr(output, "tags") <- paste0("cacheId:", outputHash)
  attr(output, callInCache) <- ""
  if (!identical(attr(output, ".Cache")$newCache, .CacheIsNew)) {
    stop("attributes are not correct 3")
  }
  if (!identical(attr(output, callInCache), "")) {
    stop("attributes are not correct 4")
  }
  if (!identical(attr(output, "tags"), paste0("cacheId:", outputHash))) {
    stop("attributes are not correct 5")
  }

  if (isS4(FUN)) {
    attr(output, "function") <- FUN@generic
    if (!identical(attr(output, "function"), FUN@generic)) {
      stop("There is an unknown error 03")
    }
  }
  output
}




checkConns <- function(cachePaths, conn) {
  conns <- list()
  if (!is.null(conn)) { # if the conn was passed by user
    if (!is.list(conn)) {
      conn <- list(conn)
    }
    if (!identical(length(cachePaths), length(conn))) {
      stop("conn and cachePath are both provided, but are different lengths which is not allowed")
    }
    names(conn) <- cachePaths
    conns <- conn
  }
}



createConns <- function(cachePath, conns, drv,
                        verbose = getOption("reproducible.verbose")) {
  if (useDBI()) {
    drv <- getDrv(drv)
    if (is.null(conns[[cachePath]])) {
      conns[[cachePath]] <- dbConnectAll(drv, cachePath = cachePath)
    }
  }

  isIntactRepo <- CacheIsACache(
    cachePath = cachePath, drv = drv, create = TRUE,
    conn = conns[[cachePath]], verbose = verbose
  )
  if (any(!isIntactRepo)) {
    ret <- createCache(cachePath,
                       drv = drv, conn = conns[[cachePath]],
                       force = isIntactRepo
    )
  }
  conns
}


getHashFromDB <- function(tries, conn, drv, repo, dbTabNam, outputHash) {
  if (tries > 1) {
    DBI::dbDisconnect(conn)
    conn <- dbConnectAll(drv, cachePath = repo)
  }
  .ensureCacheIdIndex(conn, dbTabNam, repo)
  qry <- paste0("SELECT * FROM ", DBI::dbQuoteIdentifier(conn, dbTabNam),
                " where \"cacheId\" = (", .sqlValues(conn, outputHash), ")")
  res <- retry(
    retries = 15, exponentialDecayBase = 1.01,
    quote(DBI::dbSendQuery(conn, qry))
  )
  isInRepo <- setDT(DBI::dbFetch(res))
  DBI::dbClearResult(res)
  isInRepo
}


getPreviousEntryInCache <- function(.functionName, verbose, data.table, setorderv, tagKey, cacheId) {
  sc <- showCache(fun = .functionName, verbose = -2)
  if (NROW(sc)) {
    messageCache("cacheId is 'previous' meaning it will recover the most recent ",
                 "cache item (accessed) that matches on .functionName: ",
                 .messageFunctionFn(.functionName), "\nPlease ensure ",
                 "the function name is precise enough for this behaviour", verbose = verbose)
    outputHashNew <- data.table::setorderv(sc[tagKey == "accessed"], "tagValue", order = -1L)
    outputHash <- outputHashNew$cacheId[1]
    sc <- sc[cacheId %in% outputHash, ]
    attr(sc, "cacheId") <- outputHash
    # sc <- showCacheFast(cacheId = outputHash)
  } else {
    sc <- NULL
  }
}
