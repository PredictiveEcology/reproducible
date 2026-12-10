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

## Downstream dependencies

There are two: SpaDES.core and SpaDES.tools. Both share this maintainer. We
ran `R CMD check` on their current CRAN versions (SpaDES.core 3.2.1 and
SpaDES.tools 2.2.0) with this version installed. Both gave Status: OK, and
their tests pass.
