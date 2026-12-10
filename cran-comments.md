## Resubmission

The first submission of 3.3.0 failed the incoming pretest on Windows. Two tests
could not write a file because a temporary path was 265 characters long, past
Windows' limit. The temporary folder name is now short, and a test checks the
path length. The NOTE about a `.git` file in the tarball is also fixed.

## Why this update

This is a feature release. It adds tools for caching results by geographic
area (`CacheGeoLedger()`, `CacheGeoRead()`, `CacheGeoWrite()` and related
functions), a record of the URLs a workflow downloads from (`urlLog()`), and an
explanation of why a `Cache()` call did not find an earlier result
(`whyNoCacheHit()`). It also fixes many bugs, listed in `NEWS.md`.

## Where it was tested

|                | Platform     | R                                  |
|----------------|--------------|------------------------------------|
| Our machines   | Ubuntu 24.04 | 4.6.1                              |
| GitHub Actions | Ubuntu       | devel, release, oldrel-1, 4.3      |
|                | Windows      | devel, release, oldrel-1, oldrel-2 |
|                | macOS        | release                            |
|                | Fedora 41    | 4.4.3                              |
| R-hub          | macOS        | release (x86_64 and arm64)         |

## Results

0 errors | 0 warnings | 0 notes

An earlier local run, on our machine under heavy load, gave one NOTE: the
`assessDataType` example took 5.6 s, almost all of it the first load of terra.
The final local run was Status: OK.

## Downstream dependencies

There are two: SpaDES.core and SpaDES.tools. Both share this maintainer. We
ran `R CMD check` on their current CRAN versions (SpaDES.core 3.2.1 and
SpaDES.tools 2.2.0) with this version installed. Both gave Status: OK, and
their tests pass.
