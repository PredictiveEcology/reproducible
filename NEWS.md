# reproducible (development version)

## New features

* New option `reproducible.acceptUrlChange` (default `FALSE`). When `TRUE`, a local file whose `.hash` sidecar names another url is kept, not downloaded again, if it passes its `CHECKSUMS.txt` row; the sidecar is rewritten for the new url. For a host that moved its files.

* `withLockFile()` has an `exclusive` argument; `exclusive = FALSE` takes a shared lock, for code that only reads, as `acquireLockFile()` already allowed.

* `reproducible.destinationPathShared` is now used for a `destinationPath` only if a hard link from
  the shared folder into it works. On a different filesystem it used to fall back to copying: a full
  copy in the shared folder plus one in every `destinationPath`. Now it is skipped for that
  `destinationPath`, with one warning per pair of folders, and the download goes only to
  `destinationPath`. Put both on one filesystem to share downloads.

* A plain-url download (`dlGeneric()`, so `prepInputs()` too) now checked against the content hash the server gives for it (an md5, sha1 or sha256 ETag in the answer to the download), unless the body is encoded or the object is server-side encrypted. A file that does not match is downloaded once more. If the second copy is the same as the first, the ETag is not a content hash (as on GitLab, Gitea and Hugging Face) and the file is kept. If the two copies differ and neither matches, it stops and names the url and both hashes, and records nothing for the file. Before, only the file size was checked.

## Bug fixes

* On Windows without `7z` or `unrar` on the PATH, extracting a `.rar` or `.7z` archive no longer searches all of "C:/Program Files" and then the whole system drive for them, which took minutes. It now looks only in the 7-Zip and WinRAR folders under Program Files.

* A file downloaded with reproducible older than 3.1.0 is used again from the shared folder (`reproducible.destinationPathShared`, or `reproducible.inputPaths`), instead of being downloaded again. Its `.hash` sidecar has the old name, without the leading dot, which the url-scoped lookup did not look for; when the server was down, `preProcess()` failed.

* `preProcess()` with a url no longer fails with "targetFile appears to be misspecified" when the shared folder (`reproducible.destinationPathShared`) is `destinationPath` itself and the archive is only in the url's folder inside it. The url's folder was put in the path twice (`<dest>/<key>/<key>/file.zip`). `test-destinationPathShared-sameFolder.R`.

* `linkOrCopy()` no longer says "Hardlinked version of file(s) created:" when it linked nothing because every target was already there and identical (kept).
* A `Cache()` hit now keeps one `accessed` tag per entry and updates it in place. It used to add a row on every hit and rewrite the whole tag file under the entry's tag lock, so a much reused entry's tag file grew without limit (45,000 rows on one shared cluster) and jobs waited minutes for the lock. The next hit on such an entry removes its older `accessed` rows. `.updateTagsRepo()` now leaves a tag as one row (file backend). `showCache()` shows one `accessed` row per entry, so `clearCache(before = )` matches an entry by its latest access only.

* Two urls whose files have the same name, preProcessed into one `destinationPath`, no longer share a file (#725). The second url was given the first url's file with no download, because CHECKSUMS.txt lists a file by name. Now, if the `.hash` sidecars beside a file name only other urls, the file is replaced by the second url's, with a message suggesting a separate `destinationPath` for each. A file with no sidecar is used as before.

* A CacheGeo ledger with a second geometry column (e.g. a core polygon kept beside the footprint) no longer swaps its geometry. The ledger was saved as a plain data.frame, so on reading the first geometry column became the geometry; the next `CacheGeoWrite()` then replaced each row's polygon with that column and dropped it. Ledgers are now saved as `sf` objects, and ledgers saved before are read with the geometry their `sf_column` names. A ledger's file changes format at its next write, so that write uploads it once even when no row changed.

* A download no longer saves a host's "not found" page as a sidecar file. Looking for a raster's or shapefile's companions beside its url (`.aux.xml`, `.msk`, `.prj`, ...), a status below 400 counted as found, and NFIS answers every missing file with a redirect to an HTML "File Not Found" page that answers 200, so that page was saved under each of those names. An HTML answer now counts as missing unless an HTML file was asked for. An archive url is no longer searched for the companions of a file inside it: they come out of the archive.

* With `reproducible.destinationPathShared` set, a url whose file has the same name as another url's file got that other file, with no request and no warning (#723). Every 3 arcmin climate tile zip has a 1 arcmin namesake, so the two kept replacing each other. Each url's file, plain or archive, now has its own folder in the shared folder, `<name>_<url key>/`, the key being the one its `.hash` sidecar is named with. A file an earlier version left in the shared root, or in an archive's `<stem>/` folder, is moved into a url's folder only if a `.hash` sidecar for that url vouches for it; otherwise it is left alone, and that url's file is downloaded once more.

* With `reproducible.destinationPathShared` set, a directory url and a Google Drive folder kept their files in the shared folder by file name, so two folders holding a file of one name could hand one's copy to the other (#725, a follow-up to #723). A folder now has its own folder in the shared folder, named from the folder's url as a file's is. A copy an earlier version left flat in the shared root is not used for a folder, and `purge = 7` on a Drive folder no longer overwrites it; the folder's files are downloaded once more.

* `prepInputs()`/`preProcess()` wrote the `.hash` sidecar (`md5:<hash>`, with the size) right after a download without checking the bytes against that hash. A file kept after failing its ETag check, or a resumed download, was then trusted by every later run, even if a job was killed before any other check. The digest line is now written only when the downloaded file has that digest. The one other record is the ETag alone (`etag:`), which later runs trust, and it is written only for a file the download check found identical on two downloads while the server's ETag is not its hash (as on Gitea or Hugging Face). In any other case (a resumed download onto a stale part, a size that no longer matches the server's) there is no sidecar and the next run digests the file.

* A download killed part-way (SIGKILL, e.g. a Slurm time limit) left its `.reproducibleDownload_*` staging folder, with the `.part` file in it, in `destinationPath` (or in `reproducible.destinationPathShared`) for good; with 100-300 MB files and many jobs they piled up. When a download starts in a folder, those older than `reproducible.stalePartHours` (default 24) are now removed. Younger ones, other files and symlinks are left alone.

* A download that gets HTTP 408, 500, 502 or 504 is retried, as it already was for 429, 503 and 618. A one-off 408 from a data host had stopped a long run.

* A COG read (`prepInputs()` with `to`, `cropTo` or `maskTo` on a `.tif` URL) now sends GDAL the user agent the user set in `reproducible.useragent`, as downloads already do. NRCan's download host answers 403 to a range request without a browser user agent, so the windowed read failed and `prepInputs()` downloaded the whole file (3.4 GB for one SCANFI v3 land-cover year). The package default is not sent.

* With `options(reproducible.useCache = FALSE)`, `Cache(fn)` (a function given with no arguments, e.g. `Cache(pkg::fn)`) returned the function instead of calling it, as `Cache()` does when caching is on. `prepInputs()` then could not read any archive over 2 GB, failing with "cannot coerce type 'closure' to vector of type 'character'" (#713). The message when neither `7z` nor `unrar` is found no longer calls every archive a 'rar' archive, and says `7z` is needed for any archive over 2 GB.

* `Cache(makeFn())`, where `makeFn()` returns a function, now returns that function, as it already did with `useCache = FALSE`. With caching on it called the function and cached what it returned. `Cache(lst$fn)` and `Cache(lst[["fn"]])` now call `fn()`, as `Cache(fn)` and `Cache(pkg::fn)` do. With caching on they failed with "unused arguments (lst, fn)"; with `useCache = FALSE` they returned the function.

* A `Cache()` hit no longer leaves the entry's lock file behind. Readers of an existing entry share its lock, and a shared lock's file was never deleted, so every entry that was ever loaded kept one. Now the last reader to let go deletes it: after releasing, it takes an exclusive lock without waiting, which works only when no other process holds the file. `test-lockFileRemove.R`.

* Waiting on a busy cache lock no longer uses up the process's file descriptors. CRAN `filelock` 1.0.3 leaves one file descriptor open every time `filelock::lock()` fails (a busy lock, a timeout, or the "Resource deadlock avoided" error on NFS), and `Cache()` retries every few seconds. One job that waited 64 minutes held 1542 descriptors and then stopped with "file descriptor is too large for select()". `reproducible` now carries the fixed `filelock` C code (r-lib/filelock#58, plus `unlock(remove = TRUE)`) in `src/` and no longer imports `filelock`, so it needs compiling. When a CRAN `filelock` release has both, delete `src/` and `R/lockfile.R` and import `filelock` again.

# reproducible 3.3.0

## New features

* `CacheGeoLs()` lists the files of a Google Drive folder (`name`, `modifiedTime`) with the same Google login handling as `CacheGeoRead()`: a folder shared "Anyone with the link" is listed with no login. It is a thin wrapper of the existing folder listing that keeps its answer, so with no internet it returns the listing last seen online (kept in the cache of `destinationPath`, if given). Folders are now listed in one place, `.gdriveLsFolder()`, which `listGoogleDriveFolder()` and the saved Drive metadata also use; a folder on a shared drive that the account is not a member of is therefore found by those too. `test-gdriveOfflineMetadata.R`.

* Each new `Cache()` entry records the reproducible version that wrote it, as the tag `reproducibleVersion` (see `showCache()`), to help spot entries made by older versions (#390). The version is read once when the package loads, so saving costs nothing extra.

* `postProcessTo()` has a `rasterize` argument. With `TRUE`, or a list of arguments for `terra::rasterize()` (e.g. `list(field = "value", fun = "max")`), a Vector `from` is cropped and projected as usual, then rasterized onto `projectTo` (or `to`), which must be Gridded; masking and writing are done on the raster, and a `SpatRaster` is returned.

* A `type = "dir"` row in the `reproducible.urlRemap` manifest is now answered from the manifest's own file rows under that folder's prefix, so `listGoogleDriveFolder()` and Drive-folder downloads work with buckets that deny anonymous ListBucket. The bucket listing is used only when no file row matches.

* `Cache(useCache = "always")` caches a call even when `options(reproducible.useCache = FALSE)` --
  which is what `SpaDES.core`'s `spades.useCache = "eventsOnly"` sets for a run -- and even when it
  is nested inside a `Cache()` call whose `useCache` is `FALSE`. Otherwise it is `TRUE`: the same
  key, hit or miss as usual. It is for a package's own calls whose repetition is known to be
  expensive, such as `LandR`'s forest-land inputs, which `fireSense` prepared once per dataYear.
  There is no off switch; delete the entry to recompute. It does not transfer: a `Cache()` nested
  inside an `"always"` call keeps its own `useCache`, and an inner `TRUE` inherits `TRUE`. Before,
  `"always"` (like any unrecognised string) happened to behave much the same, by falling through
  to `TRUE`, but nested calls inherited the string.

* `whyNoCacheHit()` answers, after the fact, the question a cache miss always
  raises: which input changed. Every cache entry already records the hash of
  each element it digested, addressed by its path into the call's arguments, so
  the answer is a comparison rather than an investigation. Give it the entry the
  surprising run wrote -- or nothing, for the most recent one -- and it names the
  differing elements against the closest previous call for the same function:

  ```
  Cache entry 7100d202c2d3ad3c (.inputObjects_canClimateData)
  Closest previous call: 034ea09a1fbd24bc (2026-09-06 22:17:33)
  1 of 44 digested elements differ:
    sim.params.canClimateData..studyAreaName  [differs]
  ```

  It reads the repository only, so it needs neither the objects nor a re-run and
  works on entries written before anything looked wrong. It complements
  `options(reproducible.showSimilar = TRUE)`, which reports at call time and
  stops descending at `reproducible.showSimilarDepth`: this descends as far as
  the recorded paths go, so a difference nested inside a parameter list is named
  in full instead of appearing as "possible, unknown, differences in a nested
  list".

* `Cache(dryRun = TRUE)` now returns, invisibly, the element-by-element digest of
  the call that would have run, instead of `NULL`. Passed to `whyNoCacheHit()`,
  it answers "why will this miss?" *before* the expensive call runs:

  ```r
  dr <- Cache(myFun, args, dryRun = TRUE)   # digests only; runs and saves nothing
  whyNoCacheHit(dr)
  ```

* `showSimilar`'s "differences in a nested list deeper than N" message now names
  `whyNoCacheHit()`, which has no depth limit, so the approximate answer points
  at the exact one.

* `whyNoCacheHit(since = )` explains a whole run rather than one call, which is
  the form a pipeline needs: in `SpaDES` the `Cache()` calls belong to modules,
  so there is no call of yours to put `dryRun` on and no `cacheId` to hand over.
  Every entry written after `since` (optionally up to `before`) is compared with
  the closest earlier call of the same function, and the summary groups the
  differences by element, so "13 entries differ on `.studyAreaName`" is one line
  rather than thirteen.

* `whyNoCacheHitOnce()` is the cache equivalent of `debugonce()`, and the
  easiest way to use any of this in a pipeline. Arm it, run the thing that
  recomputed when you expected it not to, and the first call that fails to reuse
  the cache -- *and* has an earlier call of the same function to compare against
  -- prints which elements differ and stops. The arming is then spent, so the
  next run is unaffected and there is nothing to remember to switch off. A miss
  with nothing to compare against is new work, not a slip, and does not spend the
  arming. `whyNoCacheHitOnce(k)` fires only when the closest earlier call differs
  in at most `k` elements; `whyNoCacheHitOnce(cachePath = )` confines it to one
  repository, so a miss in an unrelated cache does not spend it; and
  `whyNoCacheHitOnce(FALSE)` cancels.

  It costs nothing while a run is reusing the cache: the check sits after both
  hit paths, so a call that finds its result never reaches it and no repository
  read happens on its behalf.

* New option `reproducible.stopOnCacheMiss` is the sticky form of the same
  check, for keeping it on across a whole session.

  Cost, measured on a 37,000-entry repository with
  `reproducible.useMemoise = TRUE`: 64 s for the first check in a session (the
  cold repository read), then 0.3-0.6 s per later check of the same function and
  ~2 s the first time each other function is seen. The per-function reads are
  held for the session and dropped whenever anything is written, so they cannot
  answer with a stale view; `forgetCacheLookups()` drops them by hand.

* `padYears()` pads a `c(start, end)` pair of years to a common width, taken from
  the end year, so the two sort together. Wraps `paddedFloatToChar()`, whose
  `padL` default is the same formula.

## Enhancements

* Several processes loading the same cached entry no longer wait for each other. `Cache()` held an exclusive lock on the entry for its whole call, so on a shared file system dozens of jobs loading one large entry loaded it one at a time (jobs waited hours). A call now takes a shared lock, which any number of readers hold together, and loads a hit under it. A miss releases it, takes the exclusive lock, looks again (another process may have written the entry meanwhile), then computes and saves as before. `acquireLockFile()` and `lockFile()` gain `exclusive` (default `TRUE`, so the tag, checksums and other locks are unchanged). A shared lock's file is not deleted on release, as other readers hold it. Only a plain hit is loaded under the shared lock; a hit that would write (overwrite, a format change, file-backed parts to restore, a corrupt entry) is redone under the exclusive lock, and the clean-up of a corrupt entry no longer deletes the entry's lock files. Every SQLite connection now waits up to 5 s for a busy database, and the switch to WAL mode is made only when the database is not in it already: two processes opening the cache's database at once under the shared lock made one fail with "database is locked". `test-lockShared.R`.

* `CacheGeoWrite()` (and so `CacheGeo()`) stamps each row it writes with `writtenAt`, the time it was written (`POSIXct`, UTC); rows written before have `NA`. A reader looking for the newest row of an entry across several ledger files can read them newest-modified first and stop once its rows are newer than the next file, since no row is newer than its file. Rewriting rows unchanged keeps their old stamp, so the file is still left as it was. `test-cacheGeoFamily.R`.

* `CacheGeoRead()` on a Google Drive remote asks Drive only for the ledger's file name, not for the whole folder, so reading many ledgers from a large folder no longer lists every file each time.

* New `filesUsedTrace(script, args, folders, traceFile)`: runs an R script under `strace` (Linux; `strace` optional, see SystemRequirements) and returns a `data.frame` (`path`, `folder`, `size`) of the existing files under `folders` that the run opened, so a run can be staged on a machine without internet by copying only those inputs and cache files. An existing trace file can be given instead of running the script.

* Calls to Google Drive (`drive_get`, `drive_ls`, `drive_download`, `drive_upload` and the others, in the cloud cache, `CacheGeo()`, `prepInputs()` and the tile download) are run again after a brief failure: a timeout, DNS or connection error, HTTP 5xx, a 403 rate limit, or failed token refresh, with a wait that doubles from 2 s and is capped at 32 s (94 s in all with the default retries). Any other 403, a 404 and any other error are raised at once. The default of `reproducible.gdriveAuthRetries` is now 6 (was 2) and it sets the number of retries of every Drive call, so a project no longer needs to set it; `0` turns retrying off. The cloud cache no longer calls `retry()`: one mechanism, so a non-transient failure now raises its own error at once, not after five attempts.

* `Cache(useCloud = TRUE)` reads an entry from a Google Drive folder shared "Anyone with the link" without a Google sign-in, which a batch run could not do: the cloud path called googledrive directly, which tried to authenticate. It now reaches Drive as `prepInputs()` does (a loaded token, then a configured identity, then anonymously). With no identity a miss is computed and saved locally, and the upload and folder creation are skipped with one message. Interactive sessions and folders given by name keep googledrive's own sign-in.

* New `logUrlAccess()` records a download made without `prepInputs()`/`preProcess()` in the download ledger (`prepInputsLog()`; inside `Cache()` also as tags on the entry, replayed on a hit). `CacheGeo()`/`CacheGeoWrite()` now record the Google Drive ledger file they read or write with it. `?prepInputsLog` now describes the whole ledger: what is recorded, the cache tags and replay, the `reproducible.urlLog` modes, and why a ledger can miss an access.

* A quoted-call `dlFun` is first evaluated once in an environment with `targetFile` and `destinationPath` as `prepInputs()` uses them (the shared folder when `reproducible.destinationPathShared` is set), the `...` values, and `.callingEnv` as parent. It used to be re-run over the calling frames until its names resolved; that search remains as the fallback if the first evaluation fails.

* `studyAreaName()` has a new argument `notSupplied`. A module that falls back to a hash of its study area when the user did not set `.studyAreaName` can write `P(sim)$.studyAreaName <- studyAreaName(sim$studyArea, notSupplied = ".studyAreaName")` and get one message naming the setting, the object hashed (`sim$studyArea`) and the hash, instead of writing that message itself. The default (`NULL`) is silent, as before.

* New `CacheGeoLedger()`, `CacheGeoRead()` and `CacheGeoWrite()`, and `CacheGeo()` rebuilt on them (one help page, `?CacheGeoLedger`). A ledger is one `.rds` file of spatial rows, local or shared through a Google Drive folder, a shared-disk folder or (read-only) a URL. `CacheGeoRead()` always returns an `sf` object (0 rows if nothing matches; list-columns kept) for `match = "intersects"`, `"covers"` or `"within"`, with a `tolerance` that drops slivers; it never writes, creates a folder or uploads, and needs no Google login for a file shared "Anyone with the link". `CacheGeoWrite()` replaces the rows with the same key (or geometry) or appends, re-reads the remote just before writing, pushes only if the content changed, and merges again if another writer got in between; writers to a shared-disk folder also hold a file lock. `CacheGeo(ledger, area, compute)` runs `compute(area)` only for an area the ledger does not cover, and its errors are no longer swallowed. The old arguments (`targetFile`, `domain`, `FUN`, `action`, ...) are still accepted, with one message per session. A ledger is no longer sorted by `polygonID` version; rows stay in key order. A list-column that holds an xgboost model is kept through write, read and upsert (the rows are never passed through `as.data.table()` or `copy()`).

* `CacheGeo()`, `CacheGeoRead()` and `CacheGeoWrite()` work when the remote (Google Drive or a URL) cannot be reached, e.g. on a compute node with no internet. Only a connection failure counts (host name not resolved, connection failed, timeout); any other error is raised as before. A read uses the local copy (0 rows if there is none). A write merges into and saves the local file and records the rows in a hidden `.<file>.unpushed.rds`; the Google login is not asked for. While that file exists the local file is not replaced by the remote copy. The next write that reaches the remote merges the remote, the pending and the new rows, pushes and deletes it; a read returns the remote merged with the pending rows and pushes them if a login is available. New `CacheGeoPush()` pushes the pending rows at once. See the "Offline" section of `?CacheGeoLedger`.

* New `isConnectionError()`: `TRUE` when an error is a failure to reach the server (host not resolved, connection failed, timeout), the test the `CacheGeoLedger()` functions use to fall back to the local copy. Packages can use it around their own remote calls.

* `postProcessTo(writeTo = , gdal = )` (and `writeTo()`) now honour a `gdal` argument of GDAL creation options (e.g. `c("INTERLEAVE=BAND", "TILED=YES")`) for the written file; it was ignored and `NUM_THREADS=1` hardcoded. `NUM_THREADS=1` is still added unless the caller sets `NUM_THREADS`.

* New exported S3 generic `urlLog()` with a default method that returns the URL ledger kept as
  `reproducible.url*` Cache tags as a table (one row per cache entry and url; columns chosen with
  `which`, sorted by last use). It replaces `showCache(userTags = "reproducible.url")`, which also
  matched argument digests containing "url". Other packages, such as SpaDES.core, add methods.

* `Cache(cacheId = )` skips its "cacheId passed to override automatic digesting" message when the
  `cacheId` carries the attribute `cacheIdAnnounced = TRUE`, for callers that have already said which
  entry they are using (SpaDES.core's cacheChaining). A plain `cacheId` still prints it.

* The message "useCache is FALSE; skipping Cache on function ..." is now shown on the first skipped
  `Cache()` call in a session and then once per 50 skipped calls, and says so. With e.g. SpaDES.core's
  `options(spades.useCache = "eventsOnly")` every module-internal `Cache()` call is skipped, and the
  message printed hundreds of times per run, burying other output. `verbose >= 2` still shows every one.

* `attributesReassign()` no longer uses `setdiff()`, which was ~44% of
  `SpaDES.core::loadSimList(parse = FALSE)` on a large `simList`. Same result,
  ~21% faster load.

* `preProcess()` writes the `.hash` sidecar on the first download, rather than
  only on a later call that could re-verify the file locally. It records the
  host's content hash (md5/sha1/sha256) *and* the ETag when both are offered:
  the hash pins the bytes, the ETag is what the server can answer
  `If-None-Match` against. Hosts whose ETag is not a content hash — including
  `raw.githubusercontent.com` — previously got no sidecar at all, so every call
  re-downloaded.

* `getRemoteMetadata()` asks the remote even when `targetFile` is supplied, so
  the ETag and size are available in that case too. Previously that argument
  skipped the request entirely, leaving `remoteHash` undefined and erroring.

* The sidecar records the URL it came from, and its filename now ends in a
  digest of that URL. The previous name dropped the scheme and flattened every
  `/` to `_`, so `example.com/my_data/sub_dir` and `example.com/my/data/sub/dir`
  shared one file. Names stay human-readable; sidecars written by earlier
  versions are still found.

* New `preProcessCheckURLs()`: walk a directory, ask each recorded URL whether
  it has changed, and report. `redownload` decides what happens to anything
  that has: report only (`"no"`, the default), fetch it now (`"immediate"`), or
  remove its sidecar so the next `preProcess()` fetches it
  (`"nextPreProcess"`). Partial matches work, e.g. `"imm"`, `"next"`.
  This is the intended way to re-check — a deliberate action rather than
  `options(reproducible.checkRemoteHash = TRUE)`, which is easy to set once and
  forget. See `?preProcessCheckURLs`.

* `options(reproducible.checkRemoteHash = TRUE)` revalidates such files with a
  conditional `If-None-Match` request: one round-trip, no download. If the
  remote is unreachable the local file is used. The default is still to trust
  the sidecar. See `?reproducibleOptions`.

## Bug fixes

* A download sends a user agent the user set (`options(reproducible.useragent = )`) on every try, and through the
  `download.file()` fallback. Before, only the first try sent it, so a site that needs it (NRCan's download host
  answers 403 to a `.tif` without a browser user agent) refused every retry. The package default is still sent on
  the first try only.

* `postProcessTo()` and the other `*To()` functions rejected a CRS given as the WKT of WGS 84 or any projection on it (UTM zones, EPSG:3413, EPSG:3857), or as an upper-case `"EPSG:32610"`, with "to must be a Raster*, Spat*, sf or Spatial object". Such WKT names its datum `ENSEMBLE`, not `DATUM`. One effect: `prepInputs()` with a vector `to` and a remote GeoTiff in such a CRS (e.g. Sentinel or Landsat) always downloaded the whole file instead of the tiles it needed. Also, the windowed read of a remote GeoTiff now asks for HTTP/2 only over https (`GDAL_HTTP_VERSION = "2TLS"`), as some proxies mishandle the upgrade on plain http. `test-postProcessTo-crs.R`.

* The `.wrap()` and `.unwrap()` generics now take only `obj` and `...`. Renaming their path argument from `cachePath` to `filebackedPath` made methods written for the old name inconsistent with the generic, so `R CMD check` of SpaDES.core 3.2.1 (on CRAN) gave a WARNING in "checking S3 generic/method consistency". Each method keeps its own arguments and defaults. `test-wrapGeneric.R`.

* A `Cache()`d call given a subset of a file-backed `SpatRaster` could return the result for another subset of the same file. `.robustDigest()` digested the files, the dimensions and the layer names, but not which band of its file each layer reads, so `terra::subset(r, c(1, 1, 2))` and `terra::subset(r, c(2, 2, 1))` with the same names had the same digest; canClimateData's hindcast runs, which resample historical years, all got the first run's years from a shared cache. The digest now includes which band of which file each layer reads, unless the layers are every band of each file in order: digests of whole-file rasters are unchanged, so existing cache entries stay valid. `test-robustDigest.R`.

* A cache lock file that could not be opened (too many open files, or a file owned by another user) stopped the job instead of being retried, with filelock versions that word the error "Can't open lock file" (its main branch and the PredictiveEcology fork). `acquireLockFile()` matched only "Cannot open lock file". It now matches both. `test-fileTypeAndLock.R`.

* `prepInputs(fun = f)`, where `f` is a variable holding a function (e.g. `f <- data.table::fread`), stopped with "cannot coerce type 'closure' to vector of type 'character'" (#670). `process()` checked `fun`'s text for raster or terra readers with `grepl()`, which fails on a function. It now skips that check for a function, which a later check already covers. `test-prepInputs.R`.

* `prepInputs()` with `to` (or `cropTo`/`maskTo`) and a remote GeoTiff URL reads only the tiles it needs (`prepInputsCOG()`), but when that read could not be done it silently downloaded the whole file instead: 6.5 GB for one SCANFI v2 layer. A `to` that does not overlap the remote raster now stops with an error, and any other fallback says it is downloading the whole file. The windowed read is also faster: GDAL now decodes with 4 threads and merges tile requests during the read (and only then), so a 300 km x 300 km SCANFI v2 read (100 million cells) takes about 8 s instead of 40 s. GDAL settings the user has set are left alone. `test-prepInputsCOG.R`.

* `prepInputs()` with a large raster `to` and a remote GeoTiff is faster after the read: a 300 km x 300 km SCANFI v2 layer (100 million cells) takes 12 s in all instead of 30 s. `prepInputsCOG()` projected every cell of `to` only to get its extent; it now projects one point per pixel corner along each edge of `to`, so no edge cell is missed, together with GDAL's estimate for the empty grid of `to`, which catches a pole inside `to`. A `to` that cannot be projected (the whole globe into a conic projection) falls back to the full download as before, and a point or line `to` inside the remote raster is no longer taken as "does not overlap". `maskTo()` turned a raster `maskTo` into polygons before masking even when it was already on the grid of `from`, as it is after `projectTo()`; it now masks raster by raster then, with the same result. `test-postProcessTerra.R`.

* `preProcess()` and `prepInputs()` with `verbose = 0` no longer print "Appending checksums to CHECKSUMS.txt ..." after each download. Three of the calls that write the checksums file did not pass `verbose` on, so the message used `getOption("reproducible.verbose")` instead; downloading 2,000 files into one folder printed it 2,000 times. `test-checksums.R`.

* Rows could be lost from a `CHECKSUMS.txt` that several processes add to at once, e.g. the shared folder of `reproducible.destinationPathShared`: each process read the file, added its rows and wrote it back, and nothing kept two of these apart. Eight workers downloading 11,000 files into one shared folder left 365 rows, and some workers failed reading it. Each read-merge-write now holds a lock on the file (a hidden `.CHECKSUMS.txt.lock` beside it, as for a cache entry's tags). `test-checksumsConcurrent.R`.

* A `Cache()` hit in a large cache folder is fast again, and no longer keeps other readers of the entry waiting while it rewrites tags. Since 3.2.1.9091 every save through `saveViaTemp()` listed the whole folder of the target to find the files the save had made; a hit rewrites the entry's tag file up to three times (accessed time, url records), so in a cache folder of 2.3 million files on GPFS one hit took 1 to 3 minutes where it had taken under a second, all of it holding the entry's lock: 390 jobs reading one entry ran one at a time. `saveViaTemp()` now writes into a hidden temporary folder of its own beside the target and lists only that. `Cache()` also releases the entry's lock as soon as a hit is loaded, before the url records are rewritten (they have their own tag lock, as after a memoised hit). `test-saveViaTemp.R`, `test-lockFileRemove.R`.

* A download cut short part-way through the body is now finished instead of failing, when the server takes Range requests. Some servers end every connection after a fixed number of bytes (one ends each transfer at about 1.08 GB, with curl error 18 over HTTP/1.1 or 92 over HTTP/2), so a larger file failed on every retry. When the single-stream download in `dlGeneric()` ends early (a transfer error after some bytes arrived, or fewer bytes than `Content-Length`) and a HEAD request shows `Accept-Ranges: bytes`, it asks for the rest with `Range: bytes=<bytes received>-` (and `If-Range` with a strong `ETag`), one connection at a time, and appends the answer only if it is a `206` starting at that byte; up to `reproducible.download.resumeTries` requests (new option, default `5`; `0` turns this off). The finished file must have the server's full size. A server that answers `200` is not appended to, and the download fails as before. Downloads that complete in one transfer make the same single request as before. `test-download-resume.R`.

* Downloading a GitHub release asset no longer fails with "HTTP 618" (`jwt:expired`), which GitHub returns when the signed link it redirects to has expired. `dlGeneric()` now retries a 618, 429 or 503 up to three tries in all, each a fresh request to the original url. `test-download.R`.

* A job waiting on a cache lock no longer dies when the file system reports "Resource deadlock avoided" (EDEADLK) for a lock that is only held by another job. GPFS does this for a waiter in no lock cycle; `acquireLockFile()` now treats it as ordinary contention and keeps waiting (one message the first time). `test-lockDeadlock.R`.

* A file another process was reading could be half-written: `writeTo()` removed the target and wrote straight onto its name (GDAL then reported "not recognized as a supported file format" to a second job reading the same GeoTIFF), and the cache save, `prepInputs()`'s saved download, the download sidecars, the cache result-hash index, tiled downloads and the pre-warm of `showCache()` wrote straight to their final names too. They now write a hidden temporary file beside the target and rename it over, so the target always holds a complete file; sidecars (`.aux.xml`, shapefile `.shx`/`.dbf`/`.prj`/`.cpg`) move with it, and the `SpatRaster` `writeTo()` returns points at the final file. Writing to a temporary file and moving it into place is one function, `saveViaTemp(x, path, ..., writer = NULL)`, now exported (the save function comes from the extension of `path` by the table `prepInputs()` uses, or from `writer`) for modules' own saves; it replaces the separate copies in `CacheGeo()`, `copyFile()`, the url log and the checksums file (`CHECKSUMS.txt`). The one other place is the streamed download in `prepInputs()`, which writes a `.part` file and then calls `.renameOver()`. `test-saveViaTemp.R`.

* With a Postgres (or other server) database in `options(reproducible.drv)`, `Cache()` said "Using DBI backend." on every call, and `clearCache()` with no other arguments deleted the cache files but left every row in the database table, so the cleared entries still showed in `showCache()`. `clearCache()` now empties the table. A set `reproducible.drv` or `reproducible.conn` still means the DBI backend whatever `reproducible.useDBI` is (now documented in `?reproducibleOptions`); `Cache()` says so once, when it switches DBI on, and how to go back to the file backend. `test-cacheDrvOption.R`.

* On the DBI backend, looking up one cache entry no longer reads the whole cache table. `showCache(cacheId = )` read every row and filtered in R, and the table had no index on `cacheId`, so `Cache()`'s own lookup and `showCacheFast()` scanned it too. `showCache(cacheId = )` now asks the database for those entries only, and the table gets an index on `cacheId` (made with the table, or on first lookup for an existing cache). On a 500,000-entry cache, `showCache(cacheId = )` went from 4.9 s to 44 ms and `showCacheFast()` from 280 ms to 5 ms; both no longer grow with the cache.

* Downloading from Google Drive without `httr2` works again with googledrive 2.2.0, which dropped the `verbose` argument of `drive_download()` ("unused argument (verbose = TRUE)").

* The "Object to retrieve" message named a cached entry by the format of a file-backed object inside it (e.g. `2eb795ae5a8fe182.tif` for a `simList` holding a raster) instead of the entry's own file. The message only; what is loaded was always right. `test-cache.R`.

* `prepInputs()` with a Google Drive folder as `url` fetches only what it needs: the `archive` alone when the folder holds it, otherwise `targetFile` with its companions as `alsoExtract` says for a url (as `?prepInputs` documents). It fetched every file in the folder: reading a 100 KB table from a zip in a folder of ten model zips downloaded all of them, about 2.8 GB. `alsoExtract = "similar"` fetched nothing and `NA` failed. With neither `archive` nor `targetFile`, the whole folder is fetched as before. A folder on a shared drive the account is not a member of, which `googledrive::drive_ls()` cannot list ("Shared drive not found"), is now listed by a search across all drives, so an account given access to the folder alone (e.g., a service account) can read from it.

* A first `prepInputs()` download of an archive into a `destinationPath` reached through a symlink extracted no files and failed with "Please install.packages('archive')", though `archive` was installed. `preProcess()` normalizes a new `destinationPath` before creating it, so the symlink stays in its path; `makeRelative()` then compared files not yet extracted (symlink kept) with the folder (now resolved), took every needed file to be outside it, and asked to extract none. `makeRelative()` now retries with the base as given on every OS, not only macOS. A rerun worked, because the folder then existed. `test-paths.R`, `test-archiveHelpers.R`.

* When every attempt to list or extract an archive fails, the error now gives each attempt's message, starting with the one made with all extraction tools. Each retry drops a tool, so the error reported was always the last attempt's "Please install.packages('archive')", whatever had gone wrong. `test-archiveHelpers.R`.

* `Cache(useCloud = TRUE)` downloading an entry saved in another `cacheSaveFormat` (e.g. qs2 on Drive, rds locally) also wrote its `.dbFile` under the local format's name, so qs2 data sat in a `.dbFile.rds`: with `cacheSaveFormat = "rds"` every such download failed ("unknown input format"), and otherwise the stray file was left behind. Once the entry's other files were removed, that lone `.dbFile` was taken for the entry saved in another format, loaded as the result and deleted, and `Cache()` failed with "cannot open the connection". Downloaded files now keep their cloud names, and a lone `.dbFile` is no longer taken for a stored object (the entry is recomputed). `test-cacheSaveFormatSwitch.R`.

* The download ledger (`prepInputsLog()`, and the url tags on cache entries) now holds every access, however `prepInputs()` was called or cached. Fixed: (1) a `Cache()` call that hit inside another `Cache()` that was computing did not pass its urls to the outer entry, so the outer entry's later hits replayed nothing (in SpaDES, an event computed around an inner `Cache(prepInputs())` hit); (2) urls read inside a `Cache()` whose function then failed were dropped; (3) a hit replayed every url under the first url's function name, with no `targetFile`, `archive` or `alsoExtract` and the current call's `destinationPath`: each url is now stored whole in a `reproducible.urlRecord` tag and replayed as recorded, and `urlLog()` can return `targetFile`, `archive`, `alsoExtract` and `destinationPath`; (4) with `reproducible.urlLog` set to an environment (as SpaDES.core does during `spades()`) or a function, nothing reached `prepInputsLog()`; (5) accesses in forked children (`parallel::mclapply()`) were lost: they now reach the parent's ledger and its open `Cache()` call; (6) `prepInputs(dlFun = )` with no `url` was not recorded. A local file read with no `url` (and no `dlFun`) is now recorded too, as `local:<absolute path>` in the `url` column, so the ledger lists every input `prepInputs()` read. `test-urlLog.R`.

* `copyFile()` (its `file.copy` route) writes a temporary file beside the destination and renames it into place, instead of writing into the destination. A process reading the destination at the same time (several jobs sharing a file) no longer sees a half-written file, and a hard link at the destination is replaced, not written through. Modification times are kept, and `overwrite = FALSE` still leaves an existing destination alone. `CacheGeo()` and the cache restore use it, replacing two copies of the same temp-and-rename code.

* `copyFile()` behaviour changes: a failed copy is now an error (it returned silently), and a folder `to` returns `<to>/<basename(from)>`. An undefined `toDir` when `to` is an existing folder (rsync and robocopy routes) is fixed. On Linux without `rsync`, or when `rsync` fails, a copy to another folder over an existing file kept the old file; it now falls back to the `file.copy` route.

* `Cache(useCloud = TRUE)` now warns when uploading a cached object to Google Drive fails, naming each file that failed and why. The failure check tested the whole list of upload results instead of each one, so it never fired: a failed upload printed only googledrive's error and the cloud copy was silently incomplete. The local cache is unaffected, and the run still continues.

* `.remoteMetadata()` (the saved Google Drive and HTTP HEAD answers used offline) rewrote the saved answer on every call that reached the remote, even when nothing had changed, so parallel jobs queued behind one clear, save and lock per file checked. It now reads the saved answer and replaces it only when the fields that identify the content differ (Drive: `id`, `name`, `md5Checksum`, `modifiedTime`, `size` per row; HEAD: ETag, content length, content disposition, not the per-request `Date`). The remote is still asked every time and its fresh answer is returned.

* `prepInputs()` can again read a public Google Drive file when `gargle_oauth_email` is set but there is no token for it, as on a CI runner. The sign-in failed with "Can't get Google credentials", was retried for about 94 s, and then the anonymous read tried to sign in again and failed the same way. That error now ends the sign-in attempt at once and the read goes ahead anonymously.

* A `Cache()` hit no longer turns an `sf` result into a `SpatVector` (or the reverse) just because the call's spatial argument has that class. Since 3.2.1.9066 every hit was converted to the class of the first `sf`/`SpatVector` argument, so `Cache(f, studyArea = <SpatVector>)` for a function that always returns `sf` gave `sf` the first time and a `SpatVector` on every later hit. The entry now records the class of that argument when it is saved, and a hit is converted only when the saved output had the class of its input and the current input has the other class. Entries saved before this are returned as they were stored.

* `Cache(useCache = "overwrite")` on an existing key no longer lets a second process into the locked section. `clearCache()` listed the entry's `<cacheId>.lock` and `<cacheId>.tags.lock` files among the entry's files and deleted the lock the caller was holding, so the next process locked a fresh file and both ran at once. `clearCache()` now never removes lock files of an entry (only the holder removes its lock, on release), and `rmFromCache()` no longer deletes the tags lock after releasing it.

* A single Cache hit printed its "Object to retrieve" and "Loaded!" messages several times when `prepInputs(fun = <long call>)` formatted over several lines, or when the cached object was stored in more than one file (e.g., a `.tif` and its `.xml`). Each is now one message; cache keys are unchanged.

* `prepInputs()` no longer keeps a download that is shorter than the file on the server. Every download was first written under `tempdir2()`; on an HPC node whose `tempdir()` is a 500 MB tmpfs, a 3.4 GB GeoTIFF filled it and was kept as 524 MB. A failed write only warned, so the download ran on, reported every byte as done, and the short file was checksummed, given a `.hash` sidecar and used by every later call. A download is now staged in a hidden folder inside `destinationPath` (under `tempdir2()` only when there is no `destinationPath`), so it is on the destination's file system and is hard-linked into place, not copied a second time. It is written under a temporary name and moved into place only when the bytes on disk match the bytes received and the server's `Content-Length`; otherwise it fails and is retried once, then stops. A copy that fails part-way (`hardLinkOrCopy()` across file systems) is now an error, not a short file. A `.hash` sidecar now records the file's size, and a local file of another size is downloaded again; a sidecar written before this is checked against the server's size while the server's ETag still matches. The "downloaded ... in Ns" progress line now gives seconds (it gave minutes for a long download). `purgeChecksums()` now writes CHECKSUMS.txt in the format `Checksums()` reads; it wrote commas, which `Checksums()` read as a single column. Warnings raised during a download are now recorded for its error handling (`warnings =` was passed to `withCallingHandlers()` instead of `warning =`), so the SSL retry can see them.

* `clearCache(cacheId = )` (and so `Cache(useCache = "overwrite")`, which Google Drive metadata checks use) listed every file in the cache storage folder, about 45 s for 1.6 million files, while `Cache()` held the entry lock. For up to 20 cacheIds it now lists only the files of those ids (`<cacheId>.*` and `<cacheId>_*`, the same files as before), about 1 s. More ids still use one full listing.

* `isConnectionError()` is now `TRUE` when googledrive fails with "Can't get Google credentials" (no Google token at all, as on an HPC compute node), also when it is the parent of a wrapping error. `CacheGeo()`, `CacheGeoRead()`, `CacheGeoWrite()` and the other Drive fallbacks then use the local copies, as they already do with no internet, instead of stopping.

* Digesting a call with an empty argument, such as `x[, 1]`, no longer fails with `argument "el" is missing`. The error came from the S4 digest of calls added in 3.2.1.9080 and stopped any `Cache()` whose arguments held such a call.

* `Cache()` of a braced pipe, e.g. `{ prepInputs(..., cropTo = area) |> terra::aggregate(fact = 8) } |> Cache()`, now keys on the terra objects the expression uses. A call's digest was the digest of its printed text, and a live `SpatVector` or `SpatRaster` prints as a pointer, so different areas got the same cacheId and the second returned the first one's result. Each S4 object inside a call is now digested with `.robustDigest()`; calls without one keep their cacheIds.

* A Google Drive 403 whose reason is `userRateLimitExceeded` or `rateLimitExceeded` ("User rate limit exceeded", the per-user request quota that many workers writing to Drive at once hit, e.g. `CacheGeoWrite()`) is retried with the wait above. It was classed with the permission 403s and raised at once, although Google documents it as retriable with backoff.

* The metadata of a file on a web server (the `HEAD` request `prepInputs()` makes for a non-Drive URL: ETag, size, date, file name) now works with no internet, as the Google Drive lookup does: the server is asked whenever it can be reached and the headers last seen online are used, with a message, when it cannot (`isConnectionError()`). With nothing saved, or any other error, the error is raised as before. Both lookups now share one saved-answer store.

* Google Drive metadata (`drive_get()` in `prepInputs()`'s download and `drive_ls()` for a folder) now works with no internet. The answer was wrapped in `Cache()`, which evaluated the Drive call before looking the entry up, so Drive was asked on every call and a cache hit still failed offline. Drive is still asked every time it can be reached (a changed remote file is seen); the answer is saved in the cache keyed on the id, and when Drive cannot be reached (`isConnectionError()`) the answer last seen online is used, with a message. With nothing saved, or any other error, the error is raised as before.

* A `CacheGeoLedger()` on Google Drive read or written with no internet now says the remote is unreachable (the read uses the local copy; the write saves locally and keeps the rows as pending, as a shared-disk ledger does). `checkAndMakeCloudFolderID()` swallowed a connection error as "no such folder", so a read said "no file on the remote yet" and a write stopped trying to create the folder.

* `prepInputs()` on a URL behind a Cloudflare browser check (e.g. Statistics Canada's census boundary files) now stops after one request and says the server needs a web browser, with the usual manual-download instructions. It used to retry and fail with a bare `HTTP 403 Forbidden`, or call it a permissions issue. No setting can get past such a check from R; `reproducible.useragent` does not help.

* Lock files are deleted when their lock is released, so a cache no longer keeps one empty `<cacheId>.lock` and `<cacheId>.tags.lock` per entry for ever (460,000 in one 233,000-entry cache, doubling every scan of `cacheOutputs/`). This needs PredictiveEcology/filelock >= 1.0.3.9002, whose `lock()` notices a lock file deleted while it waited; with another filelock, or on Windows, the files are kept as before. `options(reproducible.lockFileRemove = FALSE)` keeps them, for use while processes with an older filelock share a cache with newer ones. A `Cache()` miss also no longer lists the whole storage folder to find the entry's files.

* `Cache()` no longer reads every entry of a file-based cache each time it saves a result larger than 5 MB. To store an identical result as a link rather than a second copy, it called `showCache()` on the whole cache, which took 7 minutes per save in a cache of 230,000 entries. A small index of big results by their hash, in `resultHashes/` beside `cacheOutputs/`, now finds an identical result directly. Entries saved before this change are not linked to. `showCache()` of a large file-based cache is also faster: it lists the folder once and no longer rebuilds the table of file readers for every entry.

* A file that `prepInputs()` sends to a mirror through `reproducible.urlRemap` is downloaded in parallel pieces again, as the remap intends. `prepInputs()` remaps the url before downloading, so the downloader saw only the mirror url, which maps to itself, took it as not remapped and used a single stream.

* `preProcess()` now applies `reproducible.urlRemap` to a Google Drive URL before contacting Drive, as `prepInputs()` already did. It first asked Drive for the file's metadata to guess its name, so a file the user cannot see failed with a 404 even when the remap sent it to a public mirror.

* `Cache()` of a file-backed `SpatRaster` now also stores the companion files that exist beside its file (`.aux.xml`, `.ovr`, `.msk`; `reproducible.sidecarCandidates`), and restores a deleted one beside the file that is still there. With recent terra/GDAL a GeoTIFF's categories live only in the `.tif.aux.xml`, so a cache hit after the original files (or just the `.aux.xml`) were deleted returned a raster with no categories. `Filenames()` is unchanged.

* On a cache hit, a file-backed raster saved relative to an anchor that is another process's temp directory (SpaDES.core's `terraPath`, which holds `spat_<hash>_<pid>_<x>.tif`) is restored under the cache, not into that directory (completes #601). The anchor branch of `remapFilenames()` had no foreign-tempdir check, so the object was backed by a dead worker's scratch file that a clean-up deleted ("[readStart] file does not exist"). Entries already in the cache are fixed without re-caching.

* `CacheGeo()` with the old arguments returns what the old `CacheGeo()` returned again: `NULL`, not a 0-row `sf`, when it finds no rows for `domain` (or there is no ledger file) and writes nothing; the whole ledger after a write, not only the rows for `domain`; and, with no ledger file and `action = "nothing"`, the rows `FUN` returns (not written). fireSense_dataPrepFit tests the result with `is.data.frame()`, so an ELF with no ledger row was taken as fitted and the run stopped. Calls with the new arguments are unchanged.

* `CacheGeo()` with the old arguments (`targetFile`, `domain`, ...) chooses rows as the old `CacheGeo()` did again: every row that intersects `domain`, one that only touches it included, and none unless together they cover it (with `bufferOK = TRUE`, after a 10 km buffer). The rebuild had turned `bufferOK = TRUE` into a sliver `tolerance` of 2.5% of the ledger's extent, so a narrow polygon's own row was dropped: fireSense_dataPrepFit got 0 rows for ELF 13.1 and stopped. Calls that give `match` are unchanged.

* `CacheGeoWrite()` (and `CacheGeo()` writes) to a Google Drive ledger lost rows that other writers had added. The fetch before the merge went through `prepInputs()`, which kept a local copy that matched its own CHECKSUMS.txt (or the `destinationPathShared` copy), so a writer merged onto an old ledger even with no other process running; it is now downloaded directly. And only a shared-disk ledger was locked, so two processes could both read, then both push, and the later push dropped the other's rows (FireSense, 2026-10-08). The whole read, merge and push is now held under a file lock for a Drive ledger (in the user's cache directory, so all of a user's processes on one machine share it) and for a local-only ledger (beside the file) too.

* `prepInputs()`/`preProcess()`: on Windows without httr2, a download no longer corrupts a binary file such as SQLite. The `download.file()` fallback now uses `mode = "wb"` (#635).

* `CacheGeo()` with the old arguments stopped with "`area` is required" when an object for `FUN` in `...` had a name that is the start of `ledger`, `area`, `compute`, `match` or `tolerance` (e.g. `le = le`, as in fireSense_spreadFit and fireSense_ignitionFit): R partially matched it to that argument, which came before `...`. `...` now comes first in `CacheGeo()`, so those arguments must be named in full; unnamed arguments are still `ledger`, `area`, `compute`, ... in that order.

* The rows `CacheGeo()` and `CacheGeoWrite()` return after a write hold copies of the new rows' list-column objects: `.geoMerge()` (R/cacheGeoFamily.R) passed them through `as.data.frame()` on a data.table, which `copy()`s. A copied xgboost model is a new booster, equal but not identical to the one `FUN`/`compute` returned (fireSense_ignitionFit tests that it is). The merge now uses `setDF()`, so nothing is copied.

* `Cache()` (R/cache.R, `returnInClassOfInput()` in R/cache-helpers.R) now returns a cache hit that is an `sf` or `SpatVector` in the class of the first `sf`/`SpatVector` argument of the call. Because `sf` and `SpatVector` share a cacheId (`reproducible.digestVersion` >= 4), a call first cached with one class used to return that class when rerun with the other. The cacheId is unchanged.

* An existing but empty directory `targetFile` (e.g. an ESRI `x.gdb/` left by an earlier failed run) counted as present: `Checksums()` (R/checksums.R) gives every directory the checksum `"dir"`, so it matched its `"dir"` row in CHECKSUMS.txt whatever it held. `preProcess()` then skipped download, extraction and the copy from `destinationPathShared`, and returned the empty directory. A `"dir"` row now passes only when the files recorded under it exist (or, with none recorded, when the directory is not empty). `linkOrCopy()` also no longer warns "already exists" for a destination directory that is already there.

* `linkOrCopy()` (R/preProcess.R), given a directory, created an empty directory at the destination, linked none of its files, and still reported "Hardlinked ... no copy/copies made". A `targetFile` that is a directory, such as an ESRI file geodatabase (`x.gdb/`), could then arrive empty when `preProcess()` linked it from `destinationPathShared`. It now links every file inside the directory.

* `formatCheck()` (R/DBI.R) errored with "argument is of length zero" when no cache file existed yet and `reproducible.cacheSaveFormat` was unset, as in a fresh subprocess while another process is still writing the entry (`NULL == "check"`). It now falls back to rds, as it already did for `"check"`.

* `prepInputs()`/`preProcess()` with a `dlFun` that fails no longer saves the error object at `targetFile` (R/download.R, `downloadRemote()`); it stops with the `dlFun` error message and writes nothing, so the next call does not pick up the error as data.

* `prepInputs()`/`preProcess()` with a `dlFun` that fails no longer saves the error object at `targetFile` (R/download.R, `downloadRemote()`); it stops with the `dlFun` error message and writes nothing. A quoted-call `dlFun` is now evaluated once, with `targetFile` and `destinationPath` as `prepInputs()` uses them (the shared store when `reproducible.destinationPathShared` is set); only an object-not-found failure falls back to searching the calling frames, as before.

* `.wrap()` of a file-backed `SpatRaster` (R/exportedMethods.R, `wrapSpatRaster()`) only recorded the file's location, so a wrapped object saved with `saveRDS` could not be restored once the original file was gone. A new `copyFiles = TRUE` (passed through `...`) copies the backing file(s) into `cacheOutputs/` under `cachePath`, the place `.unwrap()` reads from, using the same helper `Cache()` uses. The default is unchanged, so `Cache()` does not copy twice.

* The first path argument of `.wrap()`, `.unwrap()` and their methods is now `filebackedPath` (it was `cachePath`): it anchors and stores file-backed objects whether or not `Cache()` is involved. `cachePath` still works, silently for now; a deprecation message will follow once SpaDES.core and clusters use `filebackedPath`. Packages that define `.wrap`/`.unwrap` methods (e.g., SpaDES.core's `simList` methods) should rename their formal; `Cache()` now passes `filebackedPath`.

* `cropTo()` with a raster `cropTo` in another CRS no longer reprojects the whole raster to get its extent. That took minutes for a 5000 x 5000 raster, and terra's grid snapping left the extent up to one cell too large or too small. It now projects 201 points along each edge of the extent, which matches the true footprint. A new help section, "Cropping to a raster in another CRS" in `?postProcessTo`, compares the methods.

* `reproducible.leaveOnDisk` (default `TRUE`) now sets `terraOptions(todisk = TRUE)` during `postProcessTo()`. It used to set `memfrac = 0` whenever `memfrac` was at terra's default `0.5`, which made `terra::project()` about 15 times slower (34 minutes instead of under a minute for one SCANFI study area). `memfrac` is no longer set to 0.

* `postProcessTo()` warns when `terraOptions(memfrac)` is below 0.1 (including 0) and uses `memfrac = 0.1` for the call, because lower values make terra very slow. To keep rasters out of memory, set `terraOptions(memfrac = 0.1, todisk = TRUE)`.

* `CacheGeo(action = "update"/"append")` stopped with "ALTLIST classes must provide a Set_elt method" when the ledger already had a row and a list-column held an xgboost model (`fireSense_ignitionFit`'s fits): the existing and new rows were joined through `as.data.table()`, whose `copy()` fails on that object. They are now joined with `rbindlist()` on the data.frames as they are.

* Replacing a file that other processes may be reading no longer leaves its path missing.
  `linkOrCopy()` unlinked the destination and then linked or copied onto it, and `prepInputs(purge = 7)`
  moved the local copies aside for the whole download, so a second process reading the file (two
  FireSense workers on one input, 2026-09-29) stopped with "The file does not exist".
  `linkOrCopy()` now makes the new file under a temporary name beside the destination and renames it over
  (on Windows, where an existing destination can block the rename, the old file is removed first).
  `purge = 7` fetches into a scratch directory inside `destinationPath` and swaps each file in that way,
  leaving the old copies untouched if the download fails; a Google Drive folder `purge = 7` replaces its
  `destinationPathShared` copies the same way instead of unlinking them.

* The header comment of `R/urlLog.R` said the default `reproducible.urlLog = NULL` keeps tags only and no
  in-memory session log. The code fills the in-memory log in the default and `TRUE` modes, as `?prepInputsLog`
  says; the comment now matches. Comments only, no change in behaviour.

* `?prepInputs` starts with a short Features table linking each feature to its argument, option or section.
  `?reproducibleOptions` no longer says the default `reproducible.urlLog = NULL` keeps no in-session list.

* `Cache()` no longer writes a copy of every file-backed raster beside its original when it memoises
  a result (`reproducible.useMemoise = TRUE`). The memoised entry is now the wrapped object, whose
  rasters point at the cache's own files, on every path (a new result, a disk hit, and
  `loadFromCache()`), and a memoise hit restores files the way a disk hit does. Two processes that
  shared an output folder used to write the same `<name>_1.tif` copy and corrupt it.

* `Copy()` of a file-backed `SpatRaster` now follows its documentation: with no `filebackedDir` the
  copy goes to a fresh temporary directory, `NULL` makes no copy, and a directory takes the copy.
  It never writes beside the original.

* `nextNumericName()` cut a file name at its first dot, so a name with a dot in it
  (`x_4.2.2.tif`) always got `_1`.

* Restoring a file-backed raster from the cache no longer deletes and rewrites a destination that
  already holds it, and a new file is written under a temporary name and renamed into place, so
  another process never reads it half-written (new internal `publishFile()`). The destination is
  a copy, never a hard link, so overwriting it in place cannot change the cache's file.

* A cached `SpatRaster` that uses some of its file's layers keeps their order, and a layer used
  more than once (a stack sampled with replacement) is restored as many times; the order used to
  come back reversed and repeats were dropped.

* With `options("reproducible.cacheSaveFormat")` unset (the default since 3.2.1.9046), a `Cache()`
  hit on a `qs2` entry rewrote its tag file (`<cacheId>.dbFile.qs2`) with `saveRDS()`. The next hit
  could not read it and failed with "qs is required but not yet installed". The tag file is now
  written in the format its file name says. A tag file already damaged this way is now read as
  rds and saved back as `qs2` on its next hit, and `loadFile()` no longer asks for `qs` when `qs`
  is only a fallback candidate.

* `CacheGeo(action = "update", ...)` returned the existing row and never evaluated `FUN` when
  `domain` was already covered by an existing entry, so a refit (e.g. `fireSense_SpreadFit` with
  `refitExisting = TRUE`) was silently discarded. `FUN` is now evaluated and the matching row(s)
  replaced, keyed on the `polygonID` column when present on both sides, otherwise on exact
  geometry equality. This is step 1 of the planned `CacheGeo` redesign.

* `options("reproducible.cacheSaveFormat")` now defaults to `NULL` instead of `"rds"`. A session
  that never set the option was indistinguishable from one that explicitly chose `"rds"`, so
  reading an existing `qs2` cache entry (via `loadFromCache()` or a `Cache()` hit) silently
  converted it to `.rds` on disk. With the option unset, an entry is now read in whatever format
  it is already stored in and is never converted; new entries are still saved as `.rds`. Setting
  the option explicitly (`"rds"`, `"qs2"`, ...) keeps the previous behaviour, including converting
  an existing entry to the requested format.

* `swapCacheFileFormat()` re-saved an entry in its new `cacheSaveFormat` without carrying over its
  existing tags, because its callers never passed `userTags`; `saveToCache()` then defaulted to a
  single `"otherFunctions"` tag, and the old entry (with its real tags) was removed. A format swap
  (e.g. changing `options(reproducible.cacheSaveFormat = ...)`) now carries the entry's existing tags
  forward, on both the file-backed and DBI cache backends. On the DBI backend, the swap also deleted
  the newly-saved row along with the old one, because `rmFromCache()` there deletes by `cacheId` only
  (no per-format column); the old entry is now removed before the new one is saved.

* `.wrap()` no longer requires terra to cache a `data.table`: it shared the terra-only branch that
  deep-copies a `data.table`, so `Cache()` of a `data.table` failed where terra is not installed.

* With `reproducible.useMemoise = TRUE`, `Cache()` memoised the object it returned, not a copy, on a
  first run. Changing the result in place (e.g. a `data.table` with `set()` or `:=`, or a later event
  changing a `simList`) changed what the next memoised hit returned. Every memoise write now goes through
  `memoiseAssign()`, which stores `makeMemoisable()` of the object.

* With `reproducible.useMemoise = TRUE`, `loadFromCache()` and `Cache()` store different forms of an
  object in the shared memoise environment, and each read only its own. A `Cache()` hit after
  `loadFromCache()` returned a `simList` as a plain `list`; `loadFromCache()` after a `Cache()` hit
  returned a `SpatRaster` still packed. Both now read through one function, `memoiseGet()`, which
  handles either form. SpaDES.core's `cacheChaining` jump calls `loadFromCache()` between `Cache()` hits.

* `saveToCache()` no longer memoises. `Cache()` overwrote that entry straight away, so it was an
  unwrap on every cache miss for nothing.

* `CacheGeo()` reads a local `targetFile` again when its content has changed. The read was cached on the
  file's name alone, so after another job appended to the file, every later call returned the first
  version. It is now keyed on the file's md5, as a Google Drive file already was. `useCache = FALSE` now
  also reaches that cached read; before, only `options(reproducible.useCache = FALSE)` switched it off.

* `CacheGeo()` can update a `.gpkg` `targetFile`. A `.gpkg` names its geometry column `geom`, and the append
  step used `$geometry`, so it failed; `checkNameHasGeom()` also broke the `sf` object when renaming the column.
  Before the fix above, the test never reached this: the `.gpkg` read returned the cached `.rds` read instead.

* `prepInputs()` no longer fetches the sf "guessing a driver" web page when the caller supplied both the file
  and `fun`. For a file extension it did not know, it looked the extension up (with rvest, over the network)
  even though nothing was left to guess, so a call such as fireSenseUtils' lightning data (`.txt` files read by
  an explicit `fun`) made rvest look required.

* `clearCache()` removes an entry's file-backed files again. They are stored as `<cacheId>_<name>`, but since the
  speedup in 3e5b888b (2025-11-03) `clearCache()` recognised an entry's files only as `<cacheId>.<ext>`. Entries that
  also tag their files (a plain `Cache()` call) were still cleaned through the tags; others, such as a cached SpaDES
  `simList`, left their rasters behind.

* `linkOrCopy()` (used by `Cache()` to store file-backed objects) no longer empties a file that is already
  in place. When some files could not be hard-linked (e.g., on another filesystem), the copy fallback also
  received a file that was being kept because its destination already held it. If that destination was a
  hard link of the source, `file.copy()` truncated both to 0 bytes: a cached terra raster and its cache copy
  were emptied, and the job then failed with "[rast] cannot open this file as a SpatRaster". The link
  results were one element shorter than the file list and were recycled over it.

* A `Cache()` call nested inside another is now counted as nested whether or not any `userTags` are
  present. The nesting level was only incremented when some `userTags` existed, and a non-skipped
  outer `Cache()` supplies one (`outerFunction:<name>`) but a skipped one does not. So under an outer
  `Cache(useCache = FALSE)` or `useCache = 0` without `userTags`, an inner `Cache(useCache = TRUE)`
  was cached, while the same call with `userTags` on the outer call was skipped; numeric `useCache`
  levels were miscounted the same way. Both now follow the documented rule: a nested `TRUE` takes the
  outermost call's `useCache`. Behaviour change: code that relied on an untagged
  `Cache(useCache = FALSE)` leaving inner `Cache()` calls on will now see them skipped.

* On the file backend, tag changes to a cache entry were not locked. Each one reads the entry's tag file,
  modifies it and writes it back, so processes sharing a cache could silently drop each other's tags --
  the `accessed` tag written on every cache hit, and tags written by callers such as SpaDES.core's
  `cacheChaining`. Every write to a tag file (`.addTagsRepo()`, `.updateTagsRepo()`, `saveDBFileSingle()`,
  `rmFromCache()`, and the format rewrite in `showCache()`) now holds `<cacheId>.tags.lock`.

* `Cache()`, the shared-input stash and tag writes now lock through one function, `acquireLockFile()`. A
  process waiting on a `Cache()` lock takes it as soon as it is released, instead of re-checking every 2.5 s.

* With `useCache = FALSE`, a `Cache()` call in the `Cache(fn(args))` or `fn(args) |> Cache()` form
  that also carried an argument `Cache()` does not have (e.g. a typo such as `.omitArgs = ` for
  `omitArgs = `) failed with `could not find function "FUN"`: the bypass took the stray argument
  as a sign of the `Cache(fn, args...)` form and called the already-evaluated result. It now calls
  only a function; anything else is returned as the result, as when caching is on.

* `reproducible.showCachePreWarm` now defaults to `interactive()` instead of `TRUE`. The pre-warm
  only pays off when a later `showCache()` in the same session finds it finished, which is what
  a person at the console waits for; a batch run (`Rscript`, `R CMD BATCH`, callr or future
  workers, knitr) rarely does. Set the option or `R_REPRODUCIBLE_SHOWCACHE_PREWARM` to turn it on
  there. An R session started with `R --interactive`, as the SpaDES.project queue workers are,
  is interactive, so those workers still switch it off explicitly.

* On a cache hit, a file-backed `SpatRaster` that had been produced in a temporary
  directory belonging to another process -- terra's `tempdir` when it is not this
  session's `tempdir()` (e.g. one scratch disk shared by many workers), or another R
  session's `Rtmp*` -- is no longer restored to that path just because the file still
  exists. The file there is named for the process that produced it, so the next clean-up
  of that process's temp files removed it from under the live object ("[project] cannot
  create dataset from source"). Such rasters now come back under the cache. A raster in
  this session's own `tempdir()` is still restored to its original path.

* The `showCache()` pre-warm process (`prepopulateCacheAsync()`, and `Cache(showSimilar = TRUE)`)
  now exits when its scan is done. It sent its result back through the fork's pipe, and an
  attached fork stays alive until the parent collects it (a result larger than the pipe buffer
  even blocks in the write). A batch job that never calls `showCache()` again never collects,
  so every such job kept an idle ~400 MB process for its whole run, and the process outlived
  the job if the job was killed. The fork is now detached: it writes its result to a temporary
  file and exits, and the next `showCache()` call reads that file.

* `prepInputs()`'s `overwrite` now applies only to the `writeTo` file, as its help page
  said. It was also passed to `preProcess()`, where it never caused a re-download (a file
  matching `CHECKSUMS.txt` is kept either way) but did decide whether a damaged local copy
  could be replaced: under the default `overwrite = FALSE`, re-running a call over such a
  file stopped with "already exists ... Use overwrite = TRUE?". A file that fails its
  checksum is now downloaded again and replaced whatever `overwrite` is, with a message
  naming the local copies (both, when `reproducible.destinationPathShared` is set).

* When `overwrite` is not supplied, `prepInputs()` replaces its own `writeTo` output, so
  re-running a call (e.g., after a `Cache` miss from a changed module set) no longer stops
  with "already exists and `overwrite = FALSE`". An explicit `overwrite = FALSE` still
  stops. Seen through `LandR::prepInputs_SCANFI_LCC_FAO()` in `Biomass_borealDataPrep`.

* `purge = 7` now downloads again. It sets aside every local copy of the call's files --
  in `destinationPath` and, with `reproducible.destinationPathShared`, in the shared stash --
  drops their `CHECKSUMS.txt` entries, and downloads, extracts and links them as on a first
  run; the old copies are put back if the download fails. Before, it only dropped the
  entries, which were then rebuilt from the files on disk, so nothing was downloaded and a
  damaged file was accepted. The checksum-mismatch error now names every local copy and
  suggests `purge = 7` instead of deleting files by hand.

* A Google Drive folder `url` now decides which files to fetch by `CHECKSUMS.txt`, like a
  single file: a file whose entry matches is kept, a missing or mismatched one is fetched,
  and `purge = 7` fetches them all. It used to go by file name only, with `overwrite` as the
  switch to fetch again.

* `preProcess(overwrite)` no longer does anything and is deprecated: it is accepted, with a
  one-time message pointing to `prepInputs(overwrite)` and `purge = 7`.

* `Cache(useCloud = TRUE)` now accepts a Google Drive folder URL that ends at the folder id,
  the form Drive's address bar gives. `checkAndMakeCloudFolderID()` took the id out with a
  pattern that needed at least one character after it, so
  `https://drive.google.com/drive/folders/<33-character id>` became a 32-character id. That
  still looked like an id, so Drive was asked for a folder that does not exist and the call
  stopped with "File not found". A URL with `?usp=...` after the id was unaffected, which is
  why this went unnoticed. The id is now read with the same helper `prepInputs()` uses for
  Drive URLs.

* `linkOrCopy()` no longer replaces a target that already holds byte-identical content.
  It unlinked every existing target before linking, so the same bytes were given a new
  inode and every other path hardlinked to the old one was stranded as a private copy.
  This bit hardest through `extractFromArchive()`, which unpacks to a temp directory and
  then moves the results to `exdir` -- and `exdir` is `destinationPathShared` itself
  whenever the lookup has redirected `destinationPath` there. Each extraction therefore
  destroyed the copy every other destination was sharing, and the next one destroyed that.
  Measured on a 15-worker run: `CA_FAO_forest_2019.tif` collected three inodes in twenty
  minutes, each orphaned at `nlink = 1`. Four sequential destinations now hold one inode
  with `nlink` 2, 3, 4, 5; before, the stash inode changed and the count reset.

* `linkOrCopy()` no longer calls `file.link()` with zero-length input, which errors with
  `no files to link from` rather than returning `logical(0)`. A set consisting only of
  directories reached it; inside `extractFromArchive()` the error was swallowed and
  retried until the extraction fallbacks ran out, surfacing as a misleading
  `Please install.packages('archive')`.

* `preProcess()` now lets only one process at a time fill `destinationPathShared` for a
  given input, so concurrent callers share one copy instead of each keeping their own.
  Filling the stash for one input takes several steps -- read `CHECKSUMS.txt`, download,
  extract, hardlink in, append the rows -- and nothing serialised them. Every process read
  the stash before any of them had written it, so every process downloaded and extracted
  its own copy and kept it; a process could also read the stash mid-write and match a
  `CHECKSUMS.txt` row whose file was not linked in yet, failing with
  `No archive exists with filename: <stash>/x.zip`. Measured with 15 concurrent consumers
  of one archive: 2 of 15 succeeded, onto 2 inodes; now 15 of 15 succeed onto 1 inode. On
  a 15-worker run, one 0.78 GB input had accumulated 86 paths across 36 inodes. The lock
  is keyed on the input, so unrelated inputs never wait on each other, and it times out
  (`reproducible.stashLockTimeout`, default one hour) rather than ever blocking a run.

* `destinationPathShared` now links files that came out of an archive, instead of leaving
  every destination with its own copy. The shared stash is scoped per archive by
  `.sharedDirsFor()`, and `runChecksums()` reads back from that scoped directory, but
  `appendChecksumsTable()` wrote its copy of the rows to the unscoped shared root -- where
  the read side never looks. An archive-derived file was therefore never found in the
  stash, so `preProcess()` re-downloaded it and then reached the "already exists at
  \<stash\>" branch of `downloadRemote()`: an error under the default
  `overwrite = FALSE`, and a private re-extraction that replaced the stash under
  `overwrite = TRUE`. Either way the hardlink count never climbed past 2. Found on a run
  with ~70 study areas sharing one stash, where hardlinking was saving 70% overall but
  148 archive-derived files still accounted for 588 GB of duplicate copies -- e.g.
  `CA_FAO_forest_2019.tif` present as 71 copies across 50 inodes.

* `postProcessTo()` registers its `terraOptions(memfrac)` restore with
  `add = TRUE`. Without it that `on.exit()` replaced any restore already registered
  in the same call, so the other option it changes (`memmax`) could be left altered
  process-wide. Only the order in which the two branches happen to run was keeping
  that from biting.

* the per-key file lock around "is it cached? -> compute -> store" is now taken for
  both cache backends. It was inside `if (!useDBI())`, so with the DBI backend no
  lock was taken and two concurrent workers reaching the same uncached key both
  computed it. SQLite's own locking cannot prevent that: the function call happens
  between two independent database operations and no transaction spans them, so WAL
  and `busy_timeout` keep the database consistent without deduplicating the
  computation. No deadlock is introduced, since this package holds no transactions,
  so a database lock never outlives a single statement and every caller takes the
  file lock first.

* Google Drive auth cascade: a transient failure no longer calls `googledrive::drive_deauth()`.
  That call is process-wide, so one network blip during reproducible's first Drive access
  left the whole R session anonymous, and every later direct `googledrive::drive_ls()` by
  another package (LandR's SCANFI folder listing, for one) failed with "Does not exist" on
  a folder that exists. After a genuine 403/404 denial the deauthorisation still happens,
  and the configured email identity is now put back once reproducible's own read is over.

* `alsoExtract = "similar"` beside a plain file url no longer fetches archive-named
  siblings (`rasterTest.zip` next to `rasterTest.tif`). A companion is a `.tfw`, `.prj`,
  `.aux.xml`; an archive sharing the stem is different data, and once fetched it was
  handed down the pipeline as an archive to extract from -- which is what has kept
  LandR's R-CMD-check red since 2026-08-24 on machines without 7-Zip. Archive siblings
  are still returned when the target itself is an archive.

* Google Drive auth cascade: a transient failure while authenticating as the configured
  identity or probing the file (token refresh against `oauth2.googleapis.com`, DNS, a
  timeout, a 5xx) no longer demotes the request to anonymous access, which on a private
  file ended in a misleading 404. Such failures are retried (`reproducible.gdriveAuthRetries`,
  default 2, with backoff); a 403/404 denial is still final. The eventual
  "Could not access the Google Drive resource" error now says which authenticated
  attempts were made and why each failed.

* `.listFilesInArchive()` no longer fails with "the condition has length > 1" on the
  system-tool path. `.checkForSimilar()` passes several *guessed* candidate archives
  (`<name>.rar`, `.tar`, `.zip`) when a download has no archive extension; the `.rar`
  first element routed to the 7-Zip/unrar branch, which handed the whole vector to
  `.testForArchiveExtract()`. Only reached when the `archive` package is not
  installed, which is why it broke every LandR CI job (and `development` since
  2026-08-29) while passing on developer machines. Candidates that are not on disk
  now return `NULL` before any tool probe, and the probe sees the first candidate only.

* `reproducible.destinationPathShared`: files extracted from an archive are now
  stored under `<shared>/<archive stem>/` (with the archive and their own
  `CHECKSUMS.txt`) instead of flat in the shared root. The flat layout keyed
  extracted files by their archive-relative name alone, so two archives with the
  same inner path -- every ClimateNA tile zip contains `Year_1991MSY/CMD_sm.asc` --
  shared one file: `preProcess()` redirected into the shared root, found the name
  in the root `CHECKSUMS.txt`, skipped extraction, and hardlinked the first
  archive's file into every later request. An archive already sitting flat in a
  pre-existing shared root is migrated into its scoped directory on first use, so
  downloads are still reused; flat extracted files are left alone and no longer
  consulted for archive contents. (#585)

* `linkOrCopy()` no longer errors when `from` and `to` contain a self-referential
  pair alongside real ones. A file already at its destination cannot be linked or
  copied onto itself -- `file.copy()` raises
  "file can not be copied both 'from' and 'to'" -- and the guard against this was
  `!all(normPath(to) %in% normPath(from))`. That is set membership rather than
  pairwise, and all-or-nothing, while the operation itself is element-wise: a call
  mixing self-referential pairs with real ones fell straight through and errored,
  taking the legitimate copies down with it. It could also skip real work, when a
  `to` happened to equal some unrelated `from`. Self-reference is now decided per
  element; those elements are reported and skipped, and the rest proceed.
  Reached in practice through `prepInputs()`/`preProcess()` when some needed files
  are already in `getOption("reproducible.inputPaths")` and others are not.

* `unwrapSpatRaster()` restores a file-backed `SpatRaster` to the directory it was
  produced in, rather than to `file.path(cachePath, basename(f))`. It had been
  unlinking the original file *before* computing the destination, which made
  `remapFilenames()`'s "is the original location still valid" test
  (`is_absolute_path(x) && file.exists(x)`) fail on the very files just deleted.
  For a raster with no resolvable anchor that test always failed, so the
  destination fell back to the cache root with the `cacheId` dropped -- and two
  cached calls whose rasters shared a basename silently overwrote one another
  there, with one call returning the other's data. The unlink now clears only the
  computed destination, after it is known.

## Internal

* Removed the internal `try2()`/`tryCatch2()` wrappers and the undocumented, non-exported
  `reproducible.useTry` option that selected between their two branches. They date from a period of
  debugging Rcpp/cache corruption; errors that were formerly trapped and inspected now propagate, so
  failures surface at their origin. The removed `stopRcppError()` helper, which rephrased a digest
  failure as "... is corrupt ... resolved by restarting the R session", is gone with it: a corrupt
  object to be digested now raises the underlying error directly.

* Added regression tests for the memoise stale-external-pointer recovery in
  `dealWithCacheRecoveryErrors()`, which the above narrowed: the `Filenames()` trigger is no longer
  reachable in normal operation, leaving the `try(output[1])` one. The tests pin the surviving
  trigger, both error signatures it matches, and the no-op cases.
# reproducible 3.2.1

## bug fixes

* **`prepInputs()` no longer errors on Linux distributions without `apt`.**
  The check for RAR support shelled out to `apt`, which exists only on
  Debian/Ubuntu; `system(..., intern = TRUE)` *errors* rather than returning
  non-zero when a command is absent, so this failed on Fedora, RHEL, Arch and
  SUSE. CRAN's `r-devel-linux-x86_64-fedora-{clang,gcc}` reported it as a check
  ERROR. It now asks `7z` itself (`7z i`), which answers the real question
  ("does this 7z support RAR?") on every platform and needs no package manager.
* `detectActiveCores()` no longer errors where `ps` is unavailable, and a
  missing `unrar` no longer fails silently: both now check for the binary with
  `Sys.which()` before calling it.
* Guidance for installing an extraction binary now covers macOS
  (`brew install p7zip`) alongside Debian/Ubuntu and RHEL/Fedora.

# reproducible 3.2.0

## CRAN policy compliance

* **Tests using Internet resources now fail gracefully on CRAN**, per CRAN policy
  — this is the issue that led to the package being archived. When a download
  terminally fails or a downloaded file no longer matches its checksum, and the
  code is running inside a test on CRAN (`testthat::is_testing()` and
  `NOT_CRAN != "true"`), the test is `skip()`-ped rather than erroring. Where
  `NOT_CRAN == "true"` (local, CI) failures still error, so regressions are not
  masked; outside tests, behaviour is unchanged.
* Test fixtures previously downloaded from a third-party personal repository —
  the source whose intermittent unavailability triggered the check failure — are
  now release assets on `PredictiveEcology/reproducible`.
* **Every example now runs during `R CMD check`.** All `\dontrun{}` and
  `\donttest{}` wrappers have been removed, so no example is exempt from being
  checked. Examples that reach a third-party server are instead gated on
  `NOT_CRAN`, keeping CRAN's machines off remote resources while local and CI
  runs still exercise them. The `prepInputs()` example now uses a 15 kB
  ecozones archive shipped in `inst/ex` (and mirrored as a release asset)
  rather than repeatedly downloading a 1.44 MB file from a federal server;
  `prepInputs` went from 7.1 s to 0.07 s and no example exceeds CRAN's 5 s
  threshold (#437).

## new features

* **URL logging.** `prepInputs()`/`preProcess()` record every file and web
  access; view with `prepInputsLog()`/`getUrlLog()`. Includes `targetFile`,
  `archive` and `alsoExtract` columns, per-`Cache` url frames, and cache-hit
  replay. On by default; `options(reproducible.urlLog = FALSE)` disables.
* **Faster, more robust downloads.** Parallel ranged downloads with per-part
  retry; progress, elapsed time and ETA shown in non-interactive/logged
  sessions; `reproducible.timeout` default raised to 12000.
* **Download mirrors** via `reproducible.urlRemap`, accepting a manifest
  `data.frame` or CSV path, with optional `id` (Google Drive) and `type` columns.
* **Google Drive without authentication** for files and folders shared "anyone
  with the link"; `showSimilar` is now cloud-aware under `useCloud`.
* **`reproducible.digestVersion`** selects the hashing scheme; version 4 (the
  new default) makes `sf`/`SpatVector` digests platform-stable and realizes
  deferred-string ALTREP vectors before hashing.
* **Cloud-optimized GeoTiff fast path** (`prepInputsCOG()`): reads only the
  spatial window of interest via `/vsicurl/`, with terra's native progress bar.
* New diagnostics: `reproducible.preDigestDump`, improved `showSimilar` output,
  and a one-time hint pointing at `getUrlLog()`/`showCache()`.
* `CacheGeo()` handles multiple overlapping (not just contained) domains.
* User-visible functions now carry `lifecycle` badges.

## behaviour changes

* **Parallelism is now controlled by three options, one per resource** —
  `reproducible.parallel.cores` (CPU-bound work, i.e. tiling),
  `reproducible.parallel.download` (concurrent ranged download connections) and
  `reproducible.parallel.upload` (concurrent Google Drive uploads). The network
  options are deliberately no longer derived from the core count, and are not
  capped by `mc.cores`; CPU work still is. `reproducible.parallel.streams` and
  `reproducible.parallel.maxConnections` are deprecated but still honoured, with
  the new options taking precedence when both are set.
  `reproducible.parallel.cores = 1L` additionally disables the background
  `showCache()` pre-warm fork, which costs one extra process.

* **Five functions are no longer exported** — `internetExists()`,
  `downloadFile()`, `loadFile()`, `checkAndMakeCloudFolderID()` and
  `prepInputsCOG()`. All are implementation details with better-maintained
  equivalents elsewhere (e.g. `curl::has_internet()`, `curl::curl_download()`)
  or no use outside this package; they continue to work internally.
* **`writeFuture()` is defunct**, and the `future`-backed background download
  and cache-write paths are removed. Both were off by default and effectively
  untested. `reproducible.futurePlan` is retained because downstream packages
  set it, but has no effect as of 3.2.0.
* `options("reproducible.gdalwarp")` is removed; it is no longer needed.
* `options("reproducible.cachePath")` is no longer pre-set — it resolves lazily
  on first use.
* `postProcessTo()` is faster, uses less memory on large rasters, and keeps
  categorical (factor) rasters categorical.

## bug fixes

* **Tiling no longer deadlocks after a `terra::writeRaster()`.** A default
  `writeRaster()` allocates a GDAL thread pool of one thread per core that is
  never released; forking such a process (as `prepInputs(numTiles = )` did via
  `mclapply()`) left the children holding GDAL mutexes no surviving thread could
  release, and they hung indefinitely. The trigger is the *child* asking GDAL
  for a worker pool, not the parent having one, so writing the tiles with
  `NUM_THREADS=1` is sufficient on its own — it holds regardless of what the
  caller did beforehand, or which version of \pkg{terra} they run.
* **A failed parallel worker no longer silently drops tiles or uploads.**
  `mclapply()` marks every value a dead worker was given as failed, and those
  results were not inspected — so a single failing worker quietly produced a
  half-complete set (observed as 2 of 4 tiles reaching Google Drive). The failed
  slice is now retried serially, and an error is raised if that also fails.
* **The last large third-party download is gone from the tests.** `test-gis.R`
  fetched a ~40 MB national fire-point archive from a federal server, on a URL
  that has since been renamed upstream and now 404s. It is replaced by a 2.8 kB
  25-point fixture shipped in `inst/ex` and hosted as a release asset.
* **`prepInputs(numTiles = )` now works without geodata configured.** It builds
  its tile grid from GADM boundaries, but called `geodata::gadm()` with no
  `path`, which errors on any machine where `geodata::geodata_path()` has never
  been set. The download location is now resolved explicitly, preferring
  somewhere persistent: `geodata_path()`, then
  `reproducible.destinationPathShared`, then `reproducible.inputPath` (under
  `tempdir()`). If GADM cannot be retrieved at all, a **warning** now says so
  and names the fixed extent used instead, rather than failing or silently
  tiling the wrong area.
* **Setting `mc.cores` no longer throttles downloads.** Concurrent connections
  defaulted to `parallelly::availableCores() - 1`, and because `availableCores()`
  honours `mc.cores`, capping CPU forking silently reduced downloads to a single
  connection.

* **Changing `options(reproducible.cacheSaveFormat)` no longer invalidates the
  cache.** On the file-backed backend every entry was silently recomputed and
  both old and new files left on disk; entries are now migrated to the new
  format. Two related defects on the same path are also fixed (`loadFile()`
  erroring with `object 'fe' not found` when given `format=`, and the
  format-retry loop giving up after the first candidate).
* **The background `showCache()` pre-warm fork is no longer leaked.** It is
  spawned only when it will be consumed, and never under a DBI backend;
  previously long sessions accumulated forks and OOM-killed CI runners. New
  advanced option `reproducible.showCachePreWarm`.
* **DBI backend:** tag values containing a single quote no longer break inserts;
  `.addTagsRepo()`/`.updateTagsRepo()` accept a named list of connections; and
  URL logging is no longer silently disabled under `useDBI(TRUE)`.
* **Google Drive:** public files no longer trigger an interactive OAuth prompt;
  authentication uses a verified fallback chain; failures report the actual
  cause; and `Cache(useCloud = TRUE)` no longer pages the entire cloud-cache
  folder. A best-effort cloud upload no longer aborts the run.
* **File-backed objects** (e.g. `terra` `SpatRaster`) are restored portably
  across machines via the new `reproducible.fileBackedAnchors`.
* **Platform-specific:** `.archiveExtractBinary()` no longer invokes `apt` on
  macOS, nor errors on Windows when more than one archive binary is installed.
* Single-stream downloads no longer hang for certain servers; parallel ranged
  downloads are used only where the server supports them.
* Assorted message and reporting fixes in `messageColoured()`/`cliCol()`,
  `getRelative()`, and direct `preProcess()` calls.
# reproducible 3.1.1

## bug fixes

* fixed a test failure (`test-destinationPathShared.R`) on file systems
  whose inode numbers exceed `.Machine$integer.max`: the inode helper now
  compares inode numbers as strings rather than coercing to integer. No
  user-facing change; the package code is unaffected.

# reproducible 3.1.0

## new features

* `prepInputsCOG`: new fast-path inside `prepInputs` for remote tiled GeoTiff
  files (including Cloud Optimized GeoTiffs). When the `url` is HTTP(S) and at
  least one of `to`, `cropTo`, or `maskTo` is supplied, only the spatial window
  of interest is fetched via GDAL's `/vsicurl/` — no full-file download. The
  windowed `SpatRaster` is returned to the normal `postProcess` pipeline for
  crop/mask/write. The fast-path can be disabled with
  `options(reproducible.useCOG = FALSE)`.

## enhancements

* The options `reproducible.inputPaths` and `reproducible.inputPathsRecursive`
  have been renamed to `reproducible.destinationPathShared` and
  `reproducible.destinationPathSharedRecursive` respectively (matching the `prepInputs`
  naming family). The old names remain fully functional as backwards-compatible
  aliases: if `reproducible.destinationPathShared` is `NULL` and `reproducible.inputPaths`
  is set, the old value is used automatically (with a deprecation message).
  Update your code by replacing `options(reproducible.inputPaths = ...)` with
  `options(reproducible.destinationPathShared = ...)` at your convenience.

* `alsoExtract` in `prepInputs`/`preProcess` now accepts regex patterns in
  addition to exact filenames. For example,
  `alsoExtract = "CMD_sm|CMD_sp"` will extract all archive members whose
  name matches that regular expression. The expansion is performed against the
  archive's file listing using `grep()`: if an element is a literal match it is
  kept as-is; otherwise it is treated as a pattern. Special sentinel values
  (`"similar"`, `"none"`, `NA`) are not affected. The expansion happens before
  file extraction whether or not the archive was already present before the call.

* `preProcess` now skips downloading when a local copy already exists and
  matches the remote version, even if it was never recorded in `CHECKSUMS.txt`
  for the current `destinationPath`. There is also a new `<cacheId>.hash` file
  placed alongside the cached repository files, that is a simpler mechanism than
  the `CHECKSUMS.txt`, i.e., one file, one hash. This was implemented because there
  were too many edge cases that were difficult to handle when there is a single
  `CHECKSUMS.txt` file. Nevertheless, the `CHECKSUMS.txt` file is still used if 
  it is present, and the `<>..hash` file is absent, so a user can manually
  place a known `CHECKSUMS.txt` file into a directory as "the canonical version".
  The new `pp_remote_hash_check` stage fetches
  remote metadata (ETag / content-length for HTTP; md5Checksum / size for Google
  Drive) and compares against the local file. A stored `.hash` file is checked
  first; if absent, file-size equality is used as a fast proxy and the hash is
  persisted for future runs. This fixes the common cluster pattern where an archive
  lives in `options("reproducible.inputPaths")` but has not yet been checksummed
  for the current run-specific `destinationPath`.

  **Design note — two-layer caching strategy:** The remote hash check and the
  local `CHECKSUMS.txt` are complementary, not competing. Remote metadata (ETags,
  `content-length`, Google Drive `md5Checksum`) solves the *bootstrapping* problem
  — confirming a file is correct before it has ever been checksummed locally.
  `CHECKSUMS.txt` then takes over for all subsequent runs: it requires no network
  round-trip, works on compute nodes without internet access, and is
  content-addressable (survives URL changes). Note that HTTP ETags are *not*
  universally content-hash-based — many servers derive them from inode + mtime,
  making cross-server or post-migration comparisons unreliable — so the remote
  check is intentionally a best-effort shortcut rather than a replacement for the
  local checksum record.

* `showCache` (when useDBI = FALSE) now has lazy memory caching. This is relevant
  for very large caches (e.g., >10,000 entries). 
  `Cache()` now lazy-spawns the `showCache` async background scan against the
  cachePath the call actually uses. With the lazy spawn, the first `Cache()` call
  in `simInit/spades` kicks off the fork, which then runs to completion in
  parallel with the simulation; subsequent `showCache()` calls return in
  ~1 second. The spawn helper is idempotent (~10 us per call). 
  
* New exported helper `prepopulateCacheAsync(cachePath)` lets workflows
  kick off the async scan explicitly (e.g. early in `setupProject()`) so
  the fork has even more wall-clock time to complete.
  
* Lots of new unit tests for new features, and to cover edge cases that were slipping
  through.

## bug fixes

* `Cache(omitArgs = TRUE)` now drops every captured argument from the cache
  digest, so the digest depends only on `FUN` itself (the function value
  -- including its body, so source edits still bust the cache) and
  `.cacheExtra`. Useful when a developer wants the cache key to be
  insensitive to the function's inputs and pin freshness via `.cacheExtra`
  (e.g. a quoted reference to runtime state) instead of enumerating every
  input or every argument to omit. Character-vector
  `omitArgs = c("a", "b")` still works as before.

* `downloadRemote`: the "before" snapshot of `destinationPath`
  taken before evaluating `dlFun` now uses `recursive = TRUE` to match the
  "after" snapshot. Previously, the non-recursive snapshot omitted files
  that were already present in subdirectories of `destinationPath`, so the
  `setdiff()` of after vs. before classified those pre-existing subdirectory
  files as newly created. They then propagated as `downloadResults$destFile`,
  triggered the "already exists at <path>. Use overwrite = TRUE?" stop later
  in the function, and surfaced as a confusing error mentioning unrelated
  stashed files (e.g. shapefile pieces extracted by an earlier `prepInputs`
  call into the same `reproducible.inputPaths`/`reproducible.destinationPathShared`).
  
* `Cache(useCloud = ...)` now accepts two character values, intended for
  separating developer and user roles when sharing a cloud-cache folder:
  `"push"` is equivalent to `TRUE` (developer role -- bidirectional;
  downloads on a cloud hit, uploads on a miss); `"pull"` is read-only (user
  role -- downloads on a cloud hit, never uploads). When `"pull"` is set
  and the local cache already has the object, the Google Drive listing is
  not fetched at all (the cloud is consulted only after a local miss). An
  invalid character value now errors at the front door of `Cache()` rather
  than silently being treated as `FALSE`.
  
* `prepInputs`/`.guessAtTargetAndFun`: no longer auto-selects OS-injected archive
  metadata when `targetFile` is unspecified. Previously, a Mac-created zip
  containing both `foo.shp` and `__MACOSX/._foo.shp` could pick the
  AppleDouble copy and fail to load. Filtering covers macOS (`__MACOSX/*`,
  `._*` AppleDouble, `.DS_Store`) and Windows (`Thumbs.db`, `desktop.ini`).
  An explicit `targetFile` pointing at one of these is still honored.

* `pp_remote_hash_check`: now skips URLs that are not `http://` or `https://`.
  Previously, `file://` URLs would attempt a HEAD-style metadata fetch and then
  call `makeRemoteHashFile`, whose URL-to-filename mapping only strips the
  `https?://` prefix; on Windows the resulting `.hash` filename retained `file:`
  and the drive-letter colon, which is not a legal Windows path character.

* `prepInputs`/`preProcess`: when called with `dlFun` only (no `url`,
  `targetFile`, or `archive`), the file produced by `dlFun` is now treated as
  the source of truth. Previously, `runChecksums` would still scan
  `getOption("reproducible.inputPaths")` and, with no canonical filename to
  look up, `Checksums()` listed every file in the stash and matched any of
  them against the stash's `CHECKSUMS.txt`. A non-empty match silently
  redirected `destinationPath` to the stash and caused `prepInputs` to load
  an unrelated file (e.g., a previously stashed shapefile instead of the
  GADM `.rds` produced by `geodata::gadm()`).

* `prepInputs`/`preProcess`: `dlFun = pkg::fn(args)` (a function call passed
  directly, without `quote()`-wrapping) is once again kept as a deferred call
  object instead of being eagerly evaluated. The previous fix for
  `dlFun = if (cond) fn else NULL` broke this canonical usage by forcing the
  lazy promise for *all* non-`quote()` expressions. The new logic keeps
  function-call expressions (`fn(args)`, `pkg::fn(args)`, `pkg:::fn(args)`)
  deferred while still evaluating control-flow expressions and bare symbols.

* `prepInputsCOG` now requires a GeoTiff-style URL extension (`.tif`, `.tiff`,
  `.cog`, `.gtiff`) before attempting a `/vsicurl/` read. Previously, any
  HTTP(S) URL combined with a spatial subsetting argument would trigger the
  fast-path, producing a confusing `GDAL Error 4 ... not recognized as being
  in a supported file format` warning when the URL pointed to an archive
  (e.g. `.zip`, `.tar.gz`).

* `lockFile` now uses `checkPath(..., create = TRUE)` instead of a silent
  `dir.create(..., showWarnings = FALSE)` when creating the lock-file directory,
  so a missing or unwritable cache directory (e.g., on a network filesystem)
  produces a clear error rather than a confusing `filelock` failure.

* Fix `.listFilesInArchive` incorrectly returning an empty file list for zip
  archives where `archive::archive()` reports `size = 0` for every entry
  (a known metadata-reading issue with certain compression variants such as
  Deflate64). When all reported sizes are zero but the archive file itself is
  non-empty, all paths are now included rather than being filtered out.

* Fix spurious "More than one possible files to load" message (and "Picking the
  last one") printed by `preProcess` even when `fun = NA`. When the user
  explicitly passes `fun = NA` (meaning: do not load the file into R),
  `.guessAtTargetAndFun` now returns immediately without inspecting or
  messaging about the extracted file list.
  
* Fix `pp_remote_hash_check` incorrectly treating a direct `.tif` (or other
  non-archive) download as an archive when the remote hash matched. The stage
  was unconditionally setting `ctx$archive <- localFile`, which caused
  downstream `pp_extract` to run `7z`/`unzip` on the plain raster file.
  Fix: only set `ctx$archive` when `.isArchive(localFile)` is non-NULL.
  
* Fix spurious `preProcess could not extract the files from the archive` error
  when files were already present on disk (e.g. extracted earlier in the same
  call or found via `reproducible.inputPaths`). In `extractFromArchive`, `result`
  was computed from the checkSums table *before* `.checkSumsUpdate()` was called,
  so freshly-extracted files had no prior entry and `NROW(result) == 0` forced the
  re-extraction branch even though `all(isOK)` was TRUE. Fix: compute `result`
  after `.checkSumsUpdate()` so it reflects current disk state. The error was
  non-fatal (caught by the surrounding `try()`) but printed an alarming message
  and wasted effort attempting a zero-file extraction.
  
* Fix `Google Drive download failed: HTTP 401 Unauthorized` error that occurred
  mid-session when downloading multiple tiles via `prepInputsWithTiles`. The raw
  `access_token` string extracted from the `gargle`/`googledrive` token expired
  (1-hour TTL) while tiles were being downloaded. Fix: force a gargle token
  refresh (via `Token2.0$refresh()`) before each `download_resumable_httr2` call,
  and retry once on 401 with a fresh token for both the httr2 and curl code paths.
  
* Fix `object 'fun' not found` error when `Cache(prepInputs, ..., fun = fun, ...)` is called
  with `fun` as a local variable name. `substitute(fun)` captured the symbol rather than
  the value; the symbol was then evaluated in the wrong frame (Cache's internal frame, not the
  user's). Fix: force the R promise directly (`funCaptured <- fun`) so resolution happens in
  the frame where the promise was created (the user's frame), regardless of call depth.
  
* Fix `filelock::lock()` "Permission denied" error under high parallelism (30+ workers).
  Three root causes: (1) deleting the `.lock` file after `unlock()` broke mutex correctness —
  workers blocked on `fcntl(F_SETLKW)` held the old inode's lock while a fresh caller
  created a new inode and acquired its own "lock" simultaneously; (2) stale `.lock` files
  owned by root (from a prior sudo/root run) caused `EACCES` at `open(O_RDWR|O_CREAT)`;
  (3) the `tryCatch` matched on "Permission denied" which is locale-dependent (varies with
  `LC_MESSAGES`) — now matches on "Cannot open lock file" (filelock's fixed C-level prefix).
  Fix: stop deleting lock files after release; wrap `filelock::lock()` in `tryCatch` with
  a 5-attempt retry loop; match on the locale-independent error prefix.
  
* `postProcess`: when 2 large polygon datasets were provided (from and to), the pre-cropping step
  failed as the buffer was not applied. This has been fixed and the buffer now scales with
  the size of the polygons.

# reproducible 3.0.0

* the package `qs` removed as an option for `CacheSaveFormat`. The user can stay with 
  declaring `options(reproducible.CacheSaveFormat = "qs")`, but it will use `qs2`. `qs`
  is being removed from CRAN;
* MacOS: key fixes for paths that have created longstanding failures;
* clearing out of stale code due to Cache rewrite;
* numerous Issues addressed;
* fixes for vignettes on especially MacOS or older R with respect to `terra::project` issues;
* improved handling of archives when e.g., `archive` package is not installed or is not
  able to deal with the compression algorithm (e.g., Deflate64 from Windows);
* `showCache` now uses a custom memoising internally. Large Cache repositories (>500GB) were
  slow to `showCache`. Because it is memoised, this only affects 2nd and subsequent calls
  in an R session. The first will still be slower.
* `CacheGeo` handles a few more cases;
* `isGoogleDriveDirectory` handles more cases correctly (i.e., works now if it is a Google ID);
* minor methods changes e.g., .wrap and .unwrap get defaults for some arguments;
* near complete rewrite of `Cache` so it is simpler and more robust. The main function is now 200 
  lines, instead of almost 700; internals all cleaner and maintainable;
* new option `reproducible.leaveOnDisk` which is only relevant for `postProcess` with 
  objects that are sometimes disk-backed and sometimes memory-based (like `SpatRaster` or `Raster`).
  The default `terra` and `raster` behaviour (which creates unpredictable behaviour, with 
  the transient compute context being the trigger for one behaviour or another)
  for these was creating unnecessarily slow `postProcessing` by bringing the objects
  to memory, sometimes, and this in turn led to unnecessarily slow `Cache` behaviour because
  `terra::wrap` is very slow for large `SpatRaster` objects. See `?reproducibleOptions`;
* `showCache` (when `useDBI()` is `FALSE`) now uses a type of internal memoising, so it 
  is much faster for large cache databases, after a first time called.
* several formerly unexported functions have been converted to `dot` functions and are now exported
  e.g., for use in other packages;
* In addition to full rewrites, numerous simplifications throughout code that is still being used;
* There are sufficient changes to the digesting that a user's Cache repository will likely
  be all or mostly rerun with these package changes. These changes to digesting were required
  because of incomplete cases that were being missed (i.e., false positive or false negatives). See
  more details below;
* many internal changes in the `postProcess` pipeline where `terra` functions are used. Now all
  functions are memory-safe, so will not bring the data to memory;
* `Cache` previously would bring some objects to memory that don't need to, e.g., `SpatRaster` from
  `terra`. These are now left on disk, as part of the `Cache` pipeline;
* `prepInputsWithTiles`: new function. `prepInputs` can now pass through a different sub-function, 
  `prepInputsWithTiles`, which can deal with (i.e., upload and download) remote files that 
  are tiled. See `?prepInputsWithTiles`;
* new experimental feature: `cacheChaining`; in cases where there are >1 `Cache` call within a single 
  function, the `cacheChaining` will `digest` the containing function (via `sys.function(-1)`)
  to determine whether it is stable between calls. If it is unchanged, then a series of 
  `Cache` calls can be eligible for chaining, meaning where each subsequent `Cache` call 
  refrains from digesting an object that was the outcome of a prior `Cache` call, within 
  the same -- and unchanged from the previous time -- function. This can dramatically 
  speed up computations when `Cache` needs to digest large objects and the `digest` step
  takes a long time;
* drop support for R 4.1 and 4.2;
* attribute that was named "call" has been changed to "callInCache" to avoid newly 
  discovered collision with xgboost package that uses that attribute name;
* many minor bugfixes;
* `format` replaces `cacheSaveFormat` as an argument so individual Cache calls can switch backend;
  this can be useful when e.g., `qs` (which tends to be faster and smaller files) does not work
  for all types of objects e.g., `xgboost`.
* `CacheGeo` added new cases that are able to be used.
* many edge cases were found that were not correctly Cached. This resulted in 2 major changes: 
  - rewrite and simplification of `Cache`;
  - modified `digest` of the arguments. These changes are not backwards compatible. Details next.
* Fixes to several ongoing "edge cases" that were difficult to address, mostly 
focused around deeply nested objects 
that are file-backed with pointers, such `terra::SpatRaster` class;
* `digest` changes include the following fixes:
  - `CacheDigest` which is used within `Cache` did not digest the names of the 
  list of arguments passed. This did not affect `.robustDigest` of a normal list, which
  keeps the names intact. 
  - file-backed objects were not correctly unique in the cache as they did not have
  the `cacheId` in the filename; now they will have the 
  `cacheId` prefixed on the file (so they sort alongside the main cache file). This 
  `cacheId` prefix is removed on recovery from the cache, overwriting 
  any files with the same name.
  - extracting the `functionName` from a function had several edge cases did not work; these now work
* To maintain as much compatibility with an other Cache database, while losing the more accurate digesting, 
  a user can set `options(reproducible.digestV3 = FALSE)`. This will keep the behaviour where
  lists are digested without their names for `CacheDigest` and `Cache`. 
  This will not affect the file-backed objects changes described above, which will ignore this
  option. 
* `useMemoise` would work with file-backed objects, but only if the file-backed object 
did not change after the caching (the pointer to the file was intact, but the file changed). 
Now, memoising will copy file-backed information from disk
each time it "retrieves a file-backed object from memory". This will result in slower
memoising than previously. However, it will be robust to downstream changes to the file.
* new function `purgeChecksums` to allow user to manually purge a file from CHECKSUMS.txt
* new options to help with backwards compatibility:
  - `reproducible.useCacheV3`: default = TRUE to use the new Cache source code
  - `reproducible.digestV3`: default = TRUE to use the new Cache digest algorithms
* `maskTo` can now use a `SpatRaster` for the mask
* minor bugfixes

# reproducible 2.1.2

* remove `PackedStatExtent` class, releasing it for `terra`; `reproducible`
now uses a `PackedStatExtent2`; this will eventually be replaced by the `terra` 
`PackedStatExtent` when this conflict is removed;
* `.robustDigest` method for `"character"` no longer will evaluate character strings as files, by 
default. A user can force the old behaviour with `options(reproducible.testCharacterAsFile = TRUE)`). 
This created unwanted, and inexplicable hanging of a computer, e.g., 
in a `data.frame` with thousands of rows of a character vector that represent filenames that
existed, but their content was not expected to be digested; 
it would take possibly hours to digest. To digest files, user must explicitly coerce to 
`"Path"` with `asPath(x)`, or `fs::as_fs_path` as the previous hanging behaviour was surprising
and could not be easily diagnosed;
* `url` in `prepInputs` can now point to a directory; use `alsoExtract` to pick files by regular expression;
* improved handling of symlinks in `remapFileNames()`;
* pass `terra::project()` arguments `use_gdal` and `by_util` through `projectTo()` to `terra::project()`;
* in some cases of downloading a file within `preProcess`, supplying a `user_agent` (which happens automatically within the function) would cause the download to fail; now there is some redundancy within `dlGeneric` that will retry without a `user_agent` if it detects this issue;

## Package dependency changes
* begin transition to use `cli`;  instead of custom messaging functions;
* rm `crayon` dependency;
* begin to replace `httr` --> convert to use `httr2` for some pieces; transition not complete;

## Bugfix
* When forcing `cacheId`, e.g., in `Cache(..., cacheId = "myCacheItem")`, `myCacheItem` was not used. Fixed.
* `prepInputs(..., fun = sf::st_read)` now works as expected ... like `prepInputs(..., fun = "sf::st_read")`

# reproducible 2.1.0

## New
* new family of functions that are called inside `postProcessTo` that use `sf::gdal_utils` directly. These are still experimental and will only be activated with `options("reproducible.gdalwarp" = TRUE)`
* default for `gdalMask` has changed default for "touches". Now has equivalent for `terra::mask(..., touches = TRUE)`, using `"-wo CUTLINE_ALL_TOUCHED=TRUE"`
* `gdalProject` now uses 2 threads, setting `"-wo NUM_THREADS=2"`; can be changed by user with `options("reproducible.gdalwarpThreads" = X)`; see `?reproducibleOptions`
* `gdal*` functions now address `datatype` issues
* `gdal*` defaults to `FLT8S` if `datatype` not passed
* `makeRelative`, `makeAbsolute` and similar have been created to ease many issues encountered in `preProcess`

## Changes
* `showSimilar` (e.g., `options(reproducible.showSimilar = 1)`) now preferentially shows the most recent item in cache if there are several with equivalent matching.
* overhaul of messaging in `Cache` and `prepInputs` families; functions are highlighted with a different colour; indent level reflects nesting of both `Cache` and `prepInputs`, so it is easier to identify which message goes with which function call.
* `preProcess` is a lot faster now for large numbers of files; uses `CHECKSUMS` more effectively and fewer times
* `retry` now captures its `expr` so it doesn't need a `quote`; is like `try` now.
* `showSimilar` mechanisms now returns the most recent, if there are >1 similar that are equivalently similar
* if a user is having troubles with `googledrive` for e.g., large files on spotting connections, instructions for using `gdown` are provided
* `showCache`, `clearCache` now have extra arguments `fun`, `cacheId`, and `...` now can take any arbitrary `tag = value` pair. The `cacheId` argument will be very fast if a user is not using `useDBI()` is `FALSE`.
* `.wrap` and `.unwrap` can now deal with `SpatVectorCollection` (a `terra` class that does not have a `wrap`/`unwrap` method in `terra`)
* ALTREP digesting when using `spooky` or `fastdigest` were not stable for `integers` and `factors`. There is now a work around in `.robustDigest` that stabilizes these by expanding them from their ALTREP representation first. Since they will be saved and recovered anyway, this will have little effect. 
* `.wrap` and `.unwrap` are becoming more mature and can handle many more classes effectively. Methods can still be written, if needed.

## Testing
* lots of testing with `cacheSaveFormat = "qs"`, which previously was not reliable especially for environments. With all recent changes to `.wrap` and `.unwrap`, these appear stable now and should be able to be used for `environments`.

## Bugfixes
* `switchDataType` can now correctly switch between `gdal` formats and `terra`
* many messaging fixes that were imprecise or missing

# reproducible 2.0.12

* re-submission after removal from CRAN

# reproducible 2.0.11

## Remove dependency
* `fastdigest` was removed from CRAN and so is removed from here.

# reproducible 2.0.10

## Bug fixes
* critical bugfixes for file-backed `SpatRaster` objects

# reproducible 2.0.9

## Enhancements
* new function `isUpdated()` to determine whether a cached object has been updated;
* `makeRelative()` is now exported for use downstream (e.g., `SpaDES.core`);
* new functions `getRelative()` and `normPathRel()` for improved symlink handling (#362);
* messaging is improved for `Cache` with the function named instead of just `cacheId`
* messaging for `prepInputs`: minor changes
* more edge cases for `Checksums` dealt with, so fewer unneeded downloads
* `wrapSpatRaster` (`wrap` for file-backed `spatRaster` objects) fixes for more edge cases
* `postProcessTo` can now use `sf::gdal_utils` for the case of `from` is a gridded object and `to` is a polygon vector. This appears to be between 2x and 10x faster in tests.
* `postProcessTo` does a pre-crop (with buffer) to make the `projectTo` faster. When both `from` and `to` are vector objects, this pre-crop appears to create slivers in some cases. This step is now skipped for these cases.
* `Cache` can now deal with unnamed functions, e.g., `Cache((function(x) x)(1))`. It will be refered to as "headless".
* `terra` would fail if internet was unavailable, even when internet is not necessary, due to needing to retrieve projection information. Many cases where this happens will now divert to use `sf`.
* `Cache` can now skip calculating `objSize`, which can take a non-trivial amount of time for large, complicated objects; see `reproducibleOptions()`

## Bug fixes
* `Filenames` for some classes returned ""; now returns NULL so character vectors are only pointers to files
* Cache on a terra object that writes file to disk, when `quick` argument is specified was failing, always creating the same object; fixed with #PR368
* `useDBI` was incorrectly used if a user had set the option prior to package loading. Now works as expected.
* several other minor
* `preProcess` deals better with more cases of nested paths in archives.
* more edge cases corrected for `inputPaths`

# reproducible 2.0.8

## Enhancements
* minor formatting changes
* sometimes a cache entry gets corrupted. Previously, a message was supplied on how to fix; now this is just tried directly instead of just suggesting a user do it.

## Bug fixes
* only use character strings when comparing `getRVersion() <= "XXX"` 
* fixes for `assessDataType` for categorical (factor) `Raster` and `SpatRaster`

# reproducible 2.0.7

## Enhancements
* Address change in `round` with `R > 4.3.1`; now a primitive, that does method dispatch. Failure was identified with unit tests, by Luke Tierney who was making the change in `base::round`.

## Bug fixes
* several identified and fixed (PRs by Ceres Barros, notably, PRs #341, #342, #343). These fix missing argument in a `.unwrap` call, and missing check in `preProcess`, when `targetFilePath` was `NULL`.
* minor documentation updates

# reproducible 2.0.5

## Enhancements
* Updates of `Copy` & new `.wrap`, `.unwrap` generics and methods to *wrap* classes that don't save well to disk as is. This uses the name similar to `terra::wrap`, but with slight differences internally to allow for `SpatRaster` objects who are file-backed and must have their files moved when they are unwrapped.
* `loadFiles` updated for more cases
* convert to using `withr` throughout testing for cleaning up
* more methods for `Filename` added, including for `Path` class
* `Cache(..., useCloud = TRUE)` had many cases that were not working; known cases are now working. Also, now file from file-backed cases are now placed inside the `cacheOutputs` folder rather than inside a separate folder (used to be "rasters")


## Bugfixes
* several small for edge cases


## Dependency changes
* none

# reproducible 2.0.4

## Enhancements
- `reproducible.useFuture` now defaults to `"multisession"`
- updated tests to deal with `data.table` development branch (#314)
- removed all use of `data.table::setattr` to deal with "modified compiler constants" issue that was detected during CRAN checks
- Improvements with testing using GitHub Actions

## Bugfixes
- `preProcess` failed when `googledrive` url filename could be found, but `destinationPath` was not `"."`
- `normPath` had different behaviour on *nix-alikes and Windows. Now it is the same.
- `SpatRaster` objects if saved to a specific, non relative (to `getwd()`) path would not be recovered correctly (#316)
- Several other Issues that addressed edge cases for `prepInputs` and family.

# reproducible 2.0.2

## Enhancements
- new optional backend for `Cache` via `options(reproducible.useDBI = FALSE)` is single data files with the same `basename` as the cached object, i.e., with the same `cacheId` in the file name. This is a replacement for `RSQLite` and will likely become the default in the next release. This approach makes cloud caching easier as all metadata are available in small binary files for each cached object. This is simpler, faster and creates far fewer package dependencies (now 11 recursive; before 27 recursive). If a user has `DBI` and `RSQLite` installed, then the backend will default to use these currently, i.e., the previous behaviour. The user can change the backend without loss of Cache data. 
- moved `raster` and `sp` to `Suggests`; no more internal functions use these. User can still work with `Raster` and `sp` class objects as before.
- `preProcess` can now handle Google docs files, if `type = ...` is passed.
- `postProcess` now uses `terra` and `sf` internally (with #253) throughout the family of `postProcess` functions. The previous `*Input` and `*Output` functions now redirect to the new `*To*` functions. These are faster, more stable, and cover vastly more cases than the previous `*Inputs` family. The old backends no longer work as before.
- minor functions to assist with transition from `raster` to `terra`: `maxFn`, `minFn`, `rasterRead`
- `.dealWithClass` and `.dealWithClassOnRecovery` are now exported generics, with several methods here, notably, list, environment, default
- other miscellaneous changes to deal with `raster` to `terra` transition (e.g. `studyAreaName` can deal with `SpatVector`)
- `prepInputs` now deals with archives that have sub-folder structure are now dealt with correctly in all examples and tests esp. #181. 
- `prepInputs` can now deal with `.gdb` files. Though, it is limited to `sf` out of the box, so e.g., Raster layers inside `gdb` files are not supported (yet?). User can pass `fun = NA` to not try to load it, but at least have the `.gdb` file locally on disk.
- `hardLinkOrCopy` now uses `linkOrCopy(symlink = FALSE)`; more cases dealt with especially nested directory structures that do not exist in the `to`.
- many GitHub issues closed after transition to using `terra` and `sf`. 
- `preProcess` had multiple changes. The following now work: archives with subfolders, archives with subfolders with identical basenames (different dirnames), gdb files, other files where `targetFile` is a directory.
- ~40 issues were closed with current release.
- code coverage now approaching 85%
- substantial changes to `preProcess` for minor efficiency gains, edge cases, code cleaning
- new function `CacheGeo` that weaves together `prepInputs` and `Cache` to create a geo-spatial caching. See help and examples.
- `maskTo` now allows `touches` arg for `terra::mask`
- `Spatial` class is also "fixed" in `fixErrorsIn`
- `prepInputs` and `preProcess` now capture `dlFun`, so user can pass unquoted `dlFun`
- `Copy` method for `SpatRaster`, with and without file-backing
- `Cache(..., useCloud = TRUE)` reworked so appears to be more robust than previously.
- `maskTo` now works even if `to` is larger than `from`
- `netCDF` works with `prepInputs`; thanks to user nbsmokee with PR #300.

## Dependency changes
- no spatial packages are automatically installed any more; to work with `prepInputs` and family, the user will have to install `terra` and `sf` at a minimum.
- `terra`, `sf` are in `Suggests`
- removed entirely: `fasterize`, `fpCompare`, `magrittr`
- moved to `Suggests`: `raster`, `sp`, `rlang`
- A normal (minimal) install of `reproducible` no longer installs `DBI`, nor does it use `RSQLite`. All cache repositories database files will be in binary individual files in the `cacheOutputs` file. If a user has `DBI` and a `SQLite` engine, then the previous behaviour will be used. 

## Defunct 
- `reproducible.useNewDigestAlgorithm` is not longer an option as the old algorithms do not work reliably.

## Defunct and removed
- removed `assessDataTypeGDAL()`, `clearStubArtifacts()`, 
- removed non-exported `digestRasterLayer2()`; `evalArgsOnly()`; `.getSourceURL()`; `.getTargetCRS()`; `.checkSums()`, `.groupedMessage()`; `.checkForAuxililaryFiles()`
- `option("reproducible.polygonShortcut")` removed

## Non exported function changes
- `.basename` renamed to `basename2`


## Bugfixes
- `Cache` was incorrectly dealing with `environment` and `environment-like` objects. Since some objects, e.g., `Spat*` objects in `terra`, must be wrapped prior to saving, environments must be scanned for these classes of objects prior to saving. This previously only occurred for `list` objects;
- When working with revdep `SpaDES.core`, there were some cases where the `Cache` was failing as it could not find the module name;
- during transition from `postProcess` (using `raster` and `sp`) to `postProcessTo`, some cases are falling through the cracks; these have being addressed.


# reproducible 1.2.16

## Dependency changes
- none

## Enhancements
- `Cache` now captures the first argument passed to it without evaluating it, so `Cache(rnorm(1))` now works as expected.
- As a result of previous, `Cache` now works with base pipe |> (with R >= 4.1). 
- Due to some internal changes in the way arguments are evaluated and digested, there may be some cache entries that will be rerun. However, in simple cases of `FUN` passed to `Cache`, there should be no problems with previous cache databases being successfully recovered. 
- Added more unit tests
- Reworked `Cache` internals so that digesting is more accurate, as the correct methods for functions are more accurately found, objects within functions are more precisely evaluated.
- Improved documentation:
  - Examples were reworked, replaced, improved;
  - All user-facing exported functions and methods now have complete documentation;
  - Added `()` in DESCRIPTION for functions;
  - Added `\value` in `.Rd` files for exported methods (structure, the class, the output meaning);
  - Remove commented code in examples.

## Bug fixes
- `postProcess` now also checks resolution when assessing whether to project 
- `prepInputs` has an internal `Cache` call for loading the object into memory; this was incorrectly evaluating all files if there were more than one file downloaded and extracted. This resulted in cases, e.g. shapefiles, being considered identical if they had the identical geometries, even if their data were different. This is fixed now as it uses the digest of all files extracted.

## Deprecated and defunct
- remove defunct argument `digestPathContent` from `Cache`
- `options("reproducible.useGDAL")` is now deprecated; the package is moving towards `terra`. 

# reproducible 1.2.11

## Dependency changes
- none

## Enhancements
- none

## Bug fixes
- fix tests for `postProcessTo` to deal with changes in GDAL/PROJ/GEOS (#253; @rsbivand)
- fixed issue with masking

# reproducible 1.2.10

## Dependency changes
- Drop support for R 3.6 (#230)
- remove `gdalUtilities`, `gdalUtils`, and `rgeos` from `Suggests`
- Added minimum versions of `raster` and `terra`, because previous versions were causing collisions.

## Enhancements
- all direct calls to GDAL are removed: only `terra` and `sf` are used throughout
- `prepInputs` can now take `fun` as a quoted expression on `x`, the object loaded by `dlFun` in `preProcess`
- `preProcess` arg `dlFun` can now be a quoted expression
- changes to the internals and outputs of `objSize`; now is primarily a wrapper around `lobstr::obj_size`, but has an option to get more detail for lists and environments.
- `.robustDigest` now deals explicitly with numerics, which digest differently on different OSs. Namely, they get rounded prior to digesting. Through trial and error, it was found that setting `options("reproducible.digestDigits" = 7)` was sufficient for all known cases. Rounding to deeper than 7 decimal places was insufficient. There are also new methods for `language`, `integer`, `data.frame` (which does each column one at a time to address the numeric issue)
- New version of `postProcess` called `postProcessTo`. This will eventually replace `postProcess` as it is much faster in all cases and simpler code base thanks to the fantastic work of Robert Hijmans (`terra`) and all the upstream work that `terra` relies on
- Minor message updates, especially for "adding to memoised copy...". The three dots made it seem like it was taking a long time. When in reality, it is instantaneous and is the last thing that happens in the `Cache` call. If there is a delay after this message, then it is the code following the `Cache` call that is (silently) slow.
- `retry` can now return a named list for the `exprBetween`, which allows for more than one object to be modified between retries.
 
## Bug fixes
- `.robustDigest` was removing Cache attributes from objects under many conditions, when it should have left them there. It is unclear what the issues were, as this would likely not have impacted `Cache`. Now these attributes are left on.
- `data.table` objects appear to not be recovered correctly from disk (e.g., from Cache repository. We have added `data.table::copy` when recovering from Cache repository
- `clearCache` and `cc` did not correctly remove file-backed raster files (when not clearing whole CacheRepo); this may have resulted in a proliferation of files, each a filename with an underscore and a new higher number. This fix should eliminate this problem.
- deal with development versions of GDAL in `getGDALVersion()` (#239)
- fix issue with `maskInputs()` when not passing `rasterToMatch`.
- fix issue with `isna.SpatialFix` when using `postProcess.quosure`


# reproducible 1.2.8

## Dependency changes
- `lwgeom` now a suggested package

## Enhancements
- `terra` class objects can now be correctly saved and recovered by `Cache`
- `fixErrors` can now distinguish `testValidity = NA` meaning don't fix errors and `testValidity = FALSE` run buffering which fixes many errors, but don't test whether there are any invalid polygons first (maybe slow), or `testValidity = TRUE` meaning test for validity, then if some are invalid, then run buffer.
- Change default option to `reproducible.useNewDigestAlgorithm = 2` which will have user visible changes. To keep old behaviour, set `options(reproducible.useNewDigestAlgorithm = 1)`
- minor changes to messaging when `options(reproducible.showSimilar)` is set. It is now more compact e.g., 3 lines instead of 5.
- added `sf` methods to `studyAreaName`

## Bug fixes
- A small, but very impactful bug that created false positive `Cache` returns; i.e., a 2nd time through a Cache would return a cached copy, when some of the arguments were different. It occurred for when the differences were in unnamed arguments only.

# reproducible 1.2.7

`reproducible` will be slowly changing the defaults for vector GIS datasets from the `sp` package to the `sf` package. 
There is a large user-visible change that will come (in the next release), which will cause `prepInputs` to read `.shp` files with `sf::st_read` instead of `raster::shapefile`, as it is much faster. To change now, set  `options("reproducible.shapefileRead" = "sf::st_read")`

## Enhancements
- default `fun` in `prepInputs` for shapefiles (`.shp`) is now `sf::st_read` if the system has `sf` installed. This can be overridden with `options("reproducible.shapefileRead" = "raster::shapefile")`, and this is indicated with a message at the moment this is occurring, as it will cause different behaviour.
- `quick` argument in `Cache` can now be a character vector, allowing individual character arguments to be digested as character vectors and others to be digested as files located at the specified path as represented by the character vector.
- `objSize` previously included objects in `namespaces`, `baseenv` and `emptyenv`, so it was generally too large. Now uses the same criteria as `pryr::object_size`
- improvements with messaging when `unzip` missing (thanks to @CeresBarros #202)
- while unzipping, will also search for `7z.exe` on Windows if the object is larger than 2GB, if can't find `unzip`.
- `fun` argument in `prepInputs` and family can now be a quoted expression.
- `archive` argument in `prepInputs` can now be `NA` which means to treat the file downloaded not as an archive, even if it has a `.zip` file extension
- many minor improvements to functioning of esp. `prepInputs`
- speed improvements during `postProcess` especially for very large objects (>5GB tested). Previously, it was running many `fixErrors` calls; now only calls `fixErrors` on fail of the proximate call (e.g., st_crop or whatever)
- `retry` now has a new argument `exprBetween` to allow for doing something after the fail (for example, if an operation fails, e.g., `st_crop`, then run `fixErrors`, then return back to `st_crop` for the retry)
- `Cache` now has MUCH better nested levels detection, with messaging... and control of how deep the Caching goes seems good, via useCache = 2 will only Cache 2 levels in...
- `archive` argument in `prepInputs` family can now be NA ... meaning do not try to unzip even if it is a `.zip` file or other standard archive extension
- `gdb.zip` files (e.g., a file with a .zip extension, but that should not be opened with an unzip-type program) can now be opened with `prepInputs(url = "whateverUrl", archive = NA, fun = "sf::st_read")`
- `fun` argument in `prepInputs` can now be a quoted function call.
- `preProcess` now does a better job with large archives that can't be correctly handled with the default `zip` and `unzip` with R, by trying `system2` calls to possible `7z.exe` or other options on Linux-alikes.

## Bug fixes
- `Copy` generic no longer has `fileBackedDir` argument. It is now passed through with the `...`. This was creating a bug with some cases where `fileBackedDir` was not being correctly executed.
- `fixErrors()` now better handles `sf` polygons with mixed geometries that include points.
- inadvertent deleting of file-backed rasters in multi-filed stacks during `Cache`
- `writeOutputs.Raster` attempted to change `datatype` of `Raster` class objects using the setReplacement `dataType<-`, without subsequently writing to disk via `writeRaster`. This created bad values in the `Raster*` object. This now performs a `writeRaster` if there is a `datatype` passed to `writeOutputs` e.g., through `prepInputs` or `postProcess`.
- `updateSlotFilename` has many more tests.
- `prepInputs(..., fun = NA)` now is the correct specification for "do not load object into R". This essentially replicates `preProcess` with same arguments.
- several minor bugfixes
- `Copy` did not correctly copy `RasterStack`s when some of the `RasterLayer` objects were in memory, some on disk; `raster::fromDisk` returned `FALSE` in those cases, so `Copy` didn't occur on the file-backed layer files. Using `Filenames` instead to determine if there are any files that need copying.

# reproducible 1.2.6

## Enhancements
- Optional (and may be default soon) -- An update to the internal digesting for file-backed Rasters that should be substantially faster, and smaller disk footprint. Set using `options("reproducible.useNewDigestAlgorithm" = 2)`
- changed default of `options("reproducible.polygonShortcut" = FALSE)` as there were still too many edge cases that were not covered.

## Bug fix
- fixed an error with *rcnst* on CRAN
- `RasterStack` objects with a single file (thus acting like a `RasterBrick`) are now handled correctly by `Cache` and `prepInputs` families, especially with new `options("reproducible.useNewDigestAlgorithm" = 2)`, though in tests, it worked with default also
- `RSQLite` now uses a RNG during `dbAppend`; this affected 2 tests (#185).

# reproducible 1.2.4

## Bug fix
- typo in date

# reproducible 1.2.3

## Bug fix
- minor url fix

# reproducible 1.2.2

## New features
- removed several uses of `rgeos`
- moved `paddedFloatToChar` to reproducible from SpaDES.core.
- increased code coverage
- Pull in legacy `%>%` code from `magrittr` to allow the cached alternative, `%C%`. With new `magrittr` pipe now in compiled source code, more of the legacy code is required here.


## Bug fixes
- several minor

# reproducible 1.2.1

## New features
- harmonized message colours that are use adjustable via options: `reproducible.messageColourPrepInputs` for all `prepInputs` functions;  `reproducible.messageColourCache` for all `Cache` functions; and `reproducible.messageColourQuestion` for questions that require user input. Defaults are `cyan`, `blue` and `green` respectively. These are user-visible colour changes.
- improved messaging for `Cache` cases where a `file.link` is used instead of saving.
- with improved messaging, now `options(reproducible.verbose = 0)` will turn off almost all messaging.
- `postProcess` and family now have `filename2 = NULL` as the default, so not saved to disk. This is a change.
- `verbose` is now an argument throughout, whose default is `getOption(reproducible.verbose)`, which is set by default to `1`. Thus, individual function calls can be more or less verbose, or the whole session via option. 

## Bug fixes
- `RasterStack` objects were not correctly saved to disk under some conditions in `postProcess` - fixed
- several minor

# reproducible 1.2.0

## New features
- `postProcess` now uses a simpler single call to `gdalwarp`, if available, for `RasterLayer` class to accomplish `cropInputs`, `projectInputs`, `maskInputs`, and `writeOutputs` all at once. This should be faster, simpler and, perhaps, more stable. It will only be invoked if the `RasterLayer` is too large to fit into RAM. To force it to be used the user must set `useGDAL = "force"` in `prepInputs` or `postProcess` or globally with `options("reproducible.useGDAL" = "force")`
- `postProcess` when using the new `gdalwarp`, has better persistence of colour table, and NA values as these are kept with better reliability
- concurrent `Cache` now works as expected (e.g., with parallel processing, it will avoid collisions) with SQLite thanks to suggestion here: <https://stackoverflow.com/a/44445010>
- updated digesting of `Raster` class objects to account for more of the metadata (including the colortable). This will change the digest value of all `Raster` layers, causing re-run of `Cache`
- removed `Require`, `pkgDep`, `trimVersionNumber`, `normPath`, `checkPath` that were moved to `Require` package. For backwards compatibility, these are imported and reexported
- address permanently or temporarily new changes in GDAL>3 and PROJ>6 in the spatial packages.
- new function `file.move` used to rename/copy files across disks (a situation where `file.rename` would fail)
- all `DBI` type functions now have default `cachePath` of `getOption("reproducible.cachePath")`
- `Cache(prepInputs, ...` on a file-backed `Raster*` class object now gives the non-Cache repository folder as the `filename(returnRaster)`. Previously, the return object would contain the cache repository as the folder for the file-backed `Raster*` 

## Dependency changes
- net reduction in number of packages that are imported from by 14. Removed completely: `backports`, `memoise`, `quickPlot`, `R.utils`, `remotes`, `tools`, and `versions`; moved to Suggests: `fastdigest`, `gdalUtils`, `googledrive`, `httr`, `qs`, `rgdal`, `sf`, `testthat`; added: `Require`. Now there are 12 non-base packages listed in Imports. This is down from 31 prior to Ver 1.0.0.

## bug fixes
- fix over-wide tables in PDF manual (#144)
- use `file.link` not `file.symlink` for `saveToCache`. This would have resulted in C Stack overflow errors due to missing original file in the `file.symlink`
- use system call to `unzip` when extracting large (>= 4GB) files (#145, @tati-micheletti)
- several minor including `projectInputs` when converting to longlat projections, `setMinMax` for `gdalwarp` results
- `Filenames` now consistently returns a character vector (#149)
- improvements to file-backed Raster caching to accommodate a few more edge cases

# reproducible 1.1.1

## New features
- none

## Dependency changes
- none

## bug fixes
- fix CRAN test failure when `file.link` does not succeed.

# reproducible 1.1.0

## New features
- begin to accommodate changes in GDAL/PROJ and associated updates to other spatial packages.
  More updates are expected as other spatial packages (namely `raster`) are updated.
- can now change `options('reproducible.cacheSaveFormat')` on the fly; cache will look for the file by `cacheId` and write it using `options('reproducible.cacheSaveFormat')`.
  If it is in another format, Cache will load it and resave it with the new format. Experimental still.
- new `Copy` methods for `refClass` objects, `SQLite` and moved `environment` method into `ANY` as it would be dispatched for unknown classes that inherit from `environment`, of which there are many and this should be intercepted
- `Require` can now handle minimum version numbers, e.g., `Require("bit (>=1.1-15.2)")`; this can be worked into downstream tools. Still experimental.
- Cache will do `file.link` or `file.symlink` if an existing Cache entry with identical output exists and it is large (currently `1e6` bytes); this will save disk space. 
- Cache database now has tags for elapsed time of "digest", "original call", and "subsequent recovery from file", `elapsedTimeDigest`, `elapsedTimeFirstRun`, and `elapsedTimeLoad`, respectively.
- Better management of temporary files in package and tests, e.g., during downloading (`preProcess`). Includes 2 new functions, `tempdir2` and `tempfile2` for use with `reproducible` package
- New option: `reproducible.tempPath`, which is used for the new control of temporary files. Defaults to `file.path(tempdir(), "reproducible")`. This feature was requested to help manage large amounts of temporary objects that were not being easily and automatically cleaned
- Copying or moving of Cache directories now works automatically if using default `drv` and `conn`; user may need to manually call `movedCache` if cache is not responding correctly.
  File-backed Rasters are automatically updated with new paths.
- Cache now treats file-backed Rasters as though they had a relative path instead of their absolute path.
  This means that Cache directories can be copied from one location to another and the file-backed `Raster*` will have their filenames updated on the fly during a Cache recovery.
  User doesn't need to do anything.
- `postProcess` now will perform simple tests and skip `cropInputs` and `projectInputs` with a message if it can, rather than using `Cache` to "skip". This should speed up `postProcess` in many cases.
- messaging with `Cache` has change. Now, `cacheId` is shown in all cases, making it easier to identify specific items in the cache.
- Automatically cleanup temporary (intermediate) raster files (with #110).

## Dependency changes
- none

## bug fixes
- `Copy` only creates a temporary directory for filebacked rasters; previously any `Copy` command was creating a temporary directory, regardless of whether it was needed
- `cropInputs.spatialObjects` had a bug when object was a large non-Raster class.
- `cropInputs` may have failed due to "self intersection" error when x was a `SpatialPolygons*` object; now catches error, runs `fixErrors` and retries `crop`.
  Great reprex by @tati-micheletti. Fixed in commit `89e652ef111af7de91a17a613c66312c1b848847 `.
- `Filenames` bugfix related to `RasterBrick`
- `prepInputs` does a better job of keeping all temporary files in a temporary folder; and cleans up after itself better.
- `prepInputs` now will not show message that it is loading object into R if `fun = NULL` (#135).

# reproducible 1.0.0

## New features

- This version is not backwards-compatible out of the box. To maintain backwards compatibility, set: `options("reproducible.useDBI" = FALSE)`
- A new backend was introduced that uses `DBI` package directly, without `archivist`. This has much improved speed. 
- New option: `options("reproducible.cacheSaveFormat")`. This can be either `rds` (default) or `qs`. All cached objects will be saved with this format. Previously it was `rda`. 
- Cache objects can now be saved with with `qs::qsave`. In many cases, this has much improved speed and file sizes compared to `rds`; however, testing across a wide range of conditions will occur before it becomes the default.
- Changed default behaviour for memoising `...` because `Cache` is now much faster, the default is to turn memoising off, via `options("reproducible.useMemoise" = FALSE)`.
  In cases of large objects, memoising should still be faster, so user can still activate it, setting the option to `TRUE`.
- Much better SQLite database handling for concurrent write attempts.
  Tested with dozens of write attempts per second by 3 cores with abundant locked database occurrences.
- `postProcess` arg `useGDAL` can now take `"force"` as the default behaviour is to not use GDAL if the problem can fit into RAM and `sf` or `raster` tools will be faster than `GDAL` tools
- `useCloud` argument in `Cache` and family has slightly modified functionality (see ?Cache new section `useCloud`) and now has more tests including edge cases, such as `useCloud = TRUE, useCache = 'overwrite'`.
  The cloud version now will also follow the `"overwrite"` command.

## Dependency changes

- deprecating `archivist`; moved to Suggests.
- removed imports for `bitops`, `dplyr`, `fasterize`, `flock`, `git2r`, `lubridate`, `RcppArmadillo`, `RCurl` and `tidyselect`. Some of these went to Suggests.

## bug fixes

- `postProcess` calls that use GDAL made more robust (including #93).
- Several minor, edge cases were detected and fixed.

# reproducible 0.2.11

## Dependency changes

- remove `dplyr` as a direct dependency. It is still an indirect dependency through `DiagrammeR`

## New features

- new option: `reproducible.showSimilarDepth` allows for a deeper assessment of nested lists for differences between the nearest cached object and the present object. This greater depth may allow more fine tuned understanding of why an object is not correctly caching
- for downloading large files from GoogleDrive (currently only implemented), if user has set `options("reproducible.futurePlan")` to something other than `FALSE`, then it will show download progress if the file is "large".

## bug fixes

- Several minor, edge cases were detected and fixed.

# reproducible 0.2.10

## Dependency changes

- made compatible with `googledrive` v 1.0.0 (#119)

## New features

- `pkgDep2`, a new convenience function to get the dependencies of the "first order" dependencies.
- `useCache`, used in many functions (incl `Cache`, `postProcess`) can now be numeric, a qualitative indicator of "how deep" nested `Cache` calls should set `useCache = TRUE` -- implemented as 1 or 2 in `postProcess` currently. See `?Cache`

## bug fixes

- `pkgDep` was becoming unreliable for unknown reasons. It has been reimplemented, much faster, without memoising. The speed gains should be immediately noticeable (6 second to 0.1 second for `pkgDep("reproducible")`)
- improved `retry` to use exponential backoff when attempting to access online resources (#121)

# reproducible 0.2.9

## New features

- Cache has 2 new arguments, `useCloud` and `cloudFolderID`. This is a new approach to cloud caching.
  It has been tested with file backed `RasterLayer`, `RasterStack` and `RasterBrick` and all normal R objects.
  It will not work for any other class of disk-backed files, e.g., `ff` or `bigmatrix`, nor is it likely to work for R6 class objects.
- Slowly deprecating cloudCache and family of functions in favour of a new approach using arguments to `Cache`, i.e., `useCache` and `cloudFolderID`
- `downloadData` from Google Drive now protects against HTTP2 error by capturing error and retrying.
  This is a curl issue for interrupted connections.

## Bug fixes

- fixes for `rcnst` errors on R-devel, tested using `devtools::check(env_vars = list("R_COMPILE_PKGS"=1, "R_JIT_STRATEGY"=4, "R_CHECK_CONSTANTS"=5))`
- other minor improvements, including fixes for #115

# reproducible 0.2.8

## New features

- new functions for accessing specific items from the `cacheRepo`: `getArtifact`, `getCacheId`, `getUserTags`
- `retry`, a new function, wraps `try` with an explicit attempt to retry the same code upon error.
  Useful for flaky functions, such as `googldrive::drive_download` which sometimes fails due to `curl` HTTP2 error.
- removed all `Rcpp` functionality as the functions were no longer faster than their R base alternatives.

## Bug fixes

- `prepInputs` was not correctly passing `useCache` 
- `cropInputs` was reprojecting extent of y as a time saving approach, but this was incorrect if `studyArea` is a `SpatialPolygon` that is not close to filling the extent. It now reprojects `studyArea` directly which will be slower, but correct. (#93)
- other minor improvements

# reproducible 0.2.7

## New features

- `CHECKSUMS.txt` should now be ordered consistently across operating systems (note: `base::order` will not succeed in doing this --> now using `.orderDotsUnderscoreFirst`)
- `cloudSyncCache` has a new argument: `cacheIds`. Now user can control entries by `cacheId`, so  can delete/upload individual objects by `cacheId`
- Experimental support within the `postProcess` family for `sf` class objects

## bug fixes

- mostly minor
- `cloudCache` bugfixes for more cases

# reproducible 0.2.6

## Dependency changes

- remove `tibble` from Imports as it's no longer being used

## New features

- remove `%>%` pipe that was long ago deprecated. User should use `%C%` if they want a pipe that is Cache-aware. See examples.
- Full rewrite of all `options` descriptions now in `reproducible`, see `?reproducibleOptions`
- now `cacheRepo` and `options("reproducible.cachePath")` can take a vector of paths. Similar to how .libPaths() works for libraries, `Cache` will search first in the first entry in the `cacheRepo`, then the second etc. until it finds an entry. It will only write to the first entry.
- new value for the option: `options("reproducible.useCache" = "devMode")`. The point of this mode is to facilitate using the Cache when functions and datasets are continually in flux, and old Cache entries are likely stale very often. In `devMode`, the cache mechanism will work as normal if the Cache call is the first time for a function OR if it successfully finds a copy in the cache based on the normal Cache mechanism. It *differs* from the normal Cache if the Cache call does *not* find a copy in the `cacheRepo`, but it does find an entry that matches based on `userTags`. In this case, it will delete the old entry in the `cacheRepo` (identified based on matching `userTags`), then continue with normal `Cache`. For this to work correctly, `userTags` must be unique for each function call. This should be used with caution as it is still experimental.
- change to how hashes are calculated. This will cause existing caches to not work correctly. To allow a user to keep old behaviour (during a transition period), the "old" algorithm can be used, with `options("reproducible.useNewDigestAlgorithm" = FALSE)`. There is a message of this change on package load.
- add experimental `cloud*` functions, especially `cloudCache` which allows sharing of Cache among collaborators. Currently only works with `googledrive`
- updated `assessDataType` to consolidate `assessDataTypeGDAL` and `assessDataType` into single function (#71, @ianmseddy)
- `cc`: new function -- a shortcut for some commonly used options for `clearCache()`
- added experimental capacity for `prepInputs` to handle `.rar` archives, on systems with correct binaries to deal with them (#86, @tati-micheletti)
- remove `fastdigest::fastdigest` as it is not return the identical hash across operating systems

## Bug fixes

- `prepInputs` on GIS objects that don't use `raster::raster` to load object were skipping `postProcess`. Fixed.
- under some circumstances, the `prepInputs` would cause virtually all entries in `CHECKSUMS.txt` to be deleted. 2 cases where this happened were identified and corrected. 
- `data.table` class objects would give an error sometimes due to use of `attr(DT)`. Internally, attributes are now added with `data.table::setattr` to deal with this.
- calling `gdalwarp` from `prostProcess` now correctly matches extent (#73, @tati-micheletti)
- files from url that have unknown extension are now guessed with by `preProcess` (#92, @tati-micheletti)

# reproducible 0.2.5

## Dependency changes

- Added `remotes` to Imports and removed `devtools`

## New features

- New value possible for `options(reproducible.useCache = 'overwrite')`, which
  allows use of `Cache` in cases where the function call has an entry in the `cacheRepo`,
  will purge it and add the output of the current call instead.
- New option `reproducible.inputPaths` (default `NULL`) and `reproducible.inputPathsRecursive`
  (default `FALSE`), which will be used in `prepInputs` as possible directory sources
  (searched recursively or not) for files being downloaded/extracted/prepared.
  This allows the using of local copies of files in (an)other location(s) instead
  of downloading them. If local location does not have the required files,
  it will proceed to download so there is little cost in setting this option.
  If files do exist on local system, the function will attempt to use a hardlink before making a copy.
- `dlGoogle()` now sets `options(httr_oob_default = TRUE)` if using Rstudio Server.
- Files in `CHECKSUMS` now sorted alphabetically.
- `Checksums` can now have a `CHECKSUMS.txt` file located in a different place than the `destinationPath`
- Attempt to select raster resampling method based on raster type if no method supplied (#63, @ianmseddy)
- `projectInputs` 
- new function `assessDataTypeGDAL`, used in `postProcess`, to identify smallest `datatype` for large Raster* objects passed to GDAL system call

    - when masking and reprojecting large `Raster` objects, enact `gdalwarp` system call if `raster::canProcessInMemory(x,4) = FALSE` for faster and memory-safe processing 
    - better handling of various data types in `Raster` objects, including factor rasters

## Bug fixes

- Work around internally inside `extractFromArchive` for large (>2GB) zip files.
  In the `R` help manual, `unzip` fails for zip files >2GB.
  This uses a system call if the zip file is too large and fails using `base::unzip`.
- Work around for `raster::getData` issues.
- Speed up of `Cache()` when deeply nested, due to `grep(sys.calls(), ...)` that would take long and hang.
- Bugfix for `preProcess(url = NULL)` (#65, @tati-micheletti)
- Improved memory performance of `clearCache` (#67), especially for large `Raster` objects that are stored as binary `R` files (i.e., `.rda`)
- Other minor bugfixes

## Other changes

- Deal with new `raster` package changes in development version of `raster` package
- Added checks for float point number issues in raster resolutions produced by `raster::projectRaster`
- `.robustDigest` now does not include `Cache`-added attributes
- Additional tests for `preProcess()` (#68, @tati-micheletti)
- Many new unit tests written, which caught several minor bugs

# reproducible 0.2.3

- fix and skip downloading test on CRAN

# reproducible 0.2.2

## Dependency changes

- Add `future` to Suggests.

## New features

- new option on non-Windows OSs to use `future` for `Cache` saving to SQLite database, via `options("reproducible.futurePlan")`, if the `future` package is installed. This is `FALSE` by default.
- If a `do.call` function is Cached, previously, it would be labelled in the database as `do.call`. Now it attempts to extract the actual function being called by the `do.call`. Messaging is similarly changed.
- new option `reproducible.ask`, logical, indicating whether `clearCache` should ask for deletions when in an interactive session
- `prepInputs`, `preProcess` and `downloadFile` now have `dlFun`, to pass a custom function for downloading (e.g., "raster::getData")
- `prepInputs` will automatically use `readRDS` if the file is a `.rds`.
- `prepInputs` will return a `list` if `fun = "base::load"`, with a message; can still pass an `envir` to obtain standard behaviour of `base::load`.
- `clearCache` - new argument `ask`.
- new function `assessDataType`, used in `postProcess`, to identify smallest `datatype` for Raster* objects, if user does not pass an explicit `datatype` in `prepInputs` or `postProcess` (#39, @CeresBarros).

## Bug fixes

- fix problems with tests introduced by recent `git2r` update (@stewid, #36).
- `.prepareRasterBackedFile` -- now will postpend an incremented numeric to a cached copy of a file-backed Raster object, if it already exists. This mirrors the behaviour of the `.rda` file. Previously, if two Cache events returned the same file name backing a Raster object, even if the content was different, it would allow the same file name. If either cached object was deleted, therefore, it would cause the other one to break as its file-backing would be missing.
- options were wrongly pointing to `spades.XXX` and should have been `reproducible.XXX`.
- `copyFile` did not perform correctly under all cases; now better handling of these cases, often sending to `file.copy` (slower, but more reliable)
- `extractFromArchive` needed a new `Checksum` function call under some circumstances
- several other minor bug fixes.
- `extractFromArchive` -- when dealing with nested zips, not all args were passed in recursively (#37, @CeresBarros)
- `prepInputs` -- arguments that were same as `Cache` were not being correctly passed internally to `Cache`, and if wrapped in Cache, it was not passed into prepInputs. Fixed.
- `.prepareFileBackedRaster` was failing in some cases (specifically if it was inside a `do.call`)  (#40, @CeresBarros).
- `Cache` was failing under some cases of `Cache(do.call, ...)`. Fixed.
- `Cache` -- when arguments to Cache were the same as the arguments in `FUN`, Cache would "take" them. Now, they are correctly passed to the `FUN`.
- `preProcess` -- writing to checksums may have produced a warning if `CHECKSUMS.txt` was not present. Now it does not.
- numerous other minor bugfixes

## Other changes

- most tests now use a standardized approach to attaching libraries, creating objects, paths, enabling easier, error resistant test building

# reproducible 0.2.1

## New features

- new functions: 

    - `convertPaths` and `convertRasterPaths` to assist with renaming moved files.
    
- `prepInputs` -- new features

    - `alsoExtract` now has more options (`NULL`, `NA`, `"similar"`) and defaults to extracting all files in an archive (`NULL`).
    - skips `postProcess` altogether if no `studyArea` or `rasterToMatch`. Previously, this would invoke Cache even if there was nothing to `postProcess`.
    
## Bug fixes

- `copyFile` correctly handles directory names containing spaces.
- `makeMemoisable` fixed to handle additional edge cases.
- other minor bug fixes.

# reproducible 0.2.0

## New features

- new functions: 

    - `prepInputs` to aid in data downloading and preparation problems, solved in a reproducible, Cache-aware way.
    - `postProcess` which is a wrapper for sequences of several other new functions (`cropInputs`, `fixErrors`, `projectInputs`, `maskInputs`, `writeOutputs`, and `determineFilename`) 
    - `downloadFile` can handle Google Drive and ftp/http(s) files
    - `zipCache` and `mergeCache`
    - `compareNA` does comparisons with NA as a possible value e.g., `compareNA(c(1,NA), c(2, NA))` returns `FALSE, TRUE`

- Cache -- new features:

    - new arguments `showSimilar`, `verbose` which can help with debugging
    - new argument `useCache` which allows turning caching on and off at a high level (e.g., options("useCache"))
    - new argument `cacheId` which allows user to hard code a result from a Cache
    - deprecated arguments: `digestPathContent` --> `quick`, `compareRasterFileLength` --> `length`
    - Cache arguments now propagate inward to nested `Cache` function calls, unless explicitly set on the inner functions
    - more precise messages provided upon each use
    - many more `userTags` added automatically to cache entries so much more powerful searching via `showCache(userTags="something")`

- `checksums` now returns a data.table with the same columns whether `write = TRUE` or `write = FALSE`. 
- `clearCache` and `showCache` now give messages and require user intervention if request to `clearCache` would be large quantities of data deleted
- `memoise::memoise` now used on 3rd run through an identical `Cache` call, dramatically speeding up in most cases
- new options: `reproducible.cachePath`, `reproducible.quick`, `reproducible.useMemoise`, `reproducible.useCache`, `reproducible.useragent`, `reproducible.verbose`
- `asPath` has a new argument indicating how deep should the path be considered when included in caching (only relevant when `quick = TRUE`)
- New vignette on using Cache
- Cache is `parallel`-safe, meaning there are `tryCatch` around every attempt at writing to SQLite database so it can be used safely on multi-threaded machines
- bug fixes, unit tests, more `imports` for packages e.g., `stats`
- updates for R 3.6.0 compact storage of sequence vectors
- experimental pipes (`%>%`, `%C%`) and assign `%<%`
- several performance enhancements

# reproducible 0.1.4

- `mergeCache`: a new function to merge two different Cache repositories
- `memoise::memoise` is now used on `loadFromLocalRepo`, meaning that the 3rd time `Cache()` is run on the same arguments (and the 2nd time in a session), the returned Cache will be from a RAM object via memoise. To stop this behaviour and use only disk-based Caching, set `options(reproducible.useMemoise = FALSE)` .
- Cache assign -- `%<%` can be used instead of normal assign, equivalent to `lhs <- Cache(rhs)`.
- new option: reproducible.verbose, set to FALSE by default, but if set to true may help understand caching behaviour, especially for complex highly nested code.
- all options now described in `?reproducible`.
- All Cache arguments other than FUN and ... will now propagate to internal, nested Cache calls, if they are not specified explicitly in each of the inner Cache calls. 
- Cached pipe operator `%C%` -- use to begin a pipe sequence, e.g., `Cache() %C% ...`
- Cache arg `sideEffect` can now be a path
- Cache arg `digestPathContent` default changed from FALSE (was for speed) to TRUE (for content accuracy)
- New function, `searchFull`, which shows the full search path, known alternatively as "scope", or "binding environments". It is where R will search for a function when requested by a user.
- Uses `memoise::memoise` for several functions (`loadFromLocalRepo`, `pkgDep`, `package_dependencies`, `available.packages`) for speed -- will impact memory at the expense of speed.
- New `Require` function 

    - attempts to create a lighter weight package reproducibility chain. This function is usable in a reproducible workflow: it includes both installing and loading of packages, it can maintain version numbers, and uses smart caching for speed. In tests, it can evaluate whether 20 packages and their dependencies (~130 packages) are installed and loaded quickly (i.e., if all TRUE,  ~0.1 seconds). This is much slower than running `require` on those 20 packages, but `require` does not check for dependencies and deal with them if missing: it just errors. This speed should be fast enough for many purposes.
    - can accept uncommented name, if length 1.
    
- remove `dplyr` from Imports
- Add `RCurl` to Imports
- change name of `digestRaster` to `.digestRaster`

# reproducible 0.1.3

- fix R CMD check errors on Solaris that were not previously resolved

# reproducible 0.1.2

- fix R CMD check errors on Solaris
- fix bug in `digestRaster` affecting in-memory rasters
- move `rgdal` to Suggests

# reproducible 0.1.1

- cleanup examples and *do* run them (per CRAN)
- add tests to ensure all exported (non-dot) functions have examples

# reproducible 0.1.0

- A new package, which takes all caching utilities out of the `SpaDES` package.
