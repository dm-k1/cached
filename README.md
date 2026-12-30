
<!-- README.md is generated from README.Rmd. Please edit that file -->

# cached

<!-- badges: start -->

[![CI](https://github.com/dm-k1/cached/actions/workflows/ci.yaml/badge.svg)](https://github.com/dm-k1/cached/actions/workflows/ci.yaml)
[![Weekly
check](https://github.com/dm-k1/cached/actions/workflows/R-CMD-check.yaml/badge.svg?event=schedule)](https://github.com/dm-k1/cached/actions/workflows/R-CMD-check.yaml?query=event%3Aschedule)
[![Codecov test
coverage](https://codecov.io/gh/dm-k1/cached/graph/badge.svg)](https://app.codecov.io/gh/dm-k1/cached)
[![R-universe
version](https://dm-k1.r-universe.dev/cached/badges/version)](https://dm-k1.r-universe.dev/cached)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

`cached()` runs a slow step once, saves its value to a file and loads it
on later runs, until something the step depends on changes. It finds the
dependencies by reading the code: the variables it uses, the functions
it calls (and the functions those call), their S3 and S4 methods, the
versions of the packages involved, the random number settings and the R
version. When one of them changes, the step runs again and a message
says what changed.

That makes it useful in scripts, R Markdown and Quarto documents and
Jupyter notebooks: a fresh session, or a re-run where only a plot
changed, does not redo the analysis, and a changed input runs the step
again. See below for [what it does not
follow](#what-it-does-not-follow).

## Installation

From [R-universe](https://dm-k1.r-universe.dev):

``` r
install.packages("cached", repos = c("https://dm-k1.r-universe.dev", "https://cloud.r-project.org"))
```

Or the newest version from GitHub:

``` r
# install.packages("pak")
pak::pak("dm-k1/cached")
```

## Example

``` r
library(cached)
dir <- file.path(tempdir(), "readme-cache")

slow_mean <- function(x) {
  Sys.sleep(1)
  mean(x)
}
x <- 1:10

cached("mean_x", slow_mean(x), dir = dir) # computed and saved
#> mean_x: computed (took 1 secs).
#> [1] 5.5
cached("mean_x", slow_mean(x), dir = dir) # loaded from the file
#> mean_x: loaded from cache (computed 2026-12-30 00:37, took 1 secs).
#> [1] 5.5

x <- 1:20
cached("mean_x", slow_mean(x), dir = dir) # x changed: computed again
#> mean_x: rerun, changed: x.
#> mean_x: computed (took 1 secs).
#> [1] 10.5
```

`cached_info()` says when a saved value was computed and with which R
and packages:

``` r
info <- cached_info("mean_x", dir = dir)
info$computed
#> [1] "2026-12-30 00:37:53 CET"
info$parts
#> [1] "the code"            "settings"            "random number state"
#> [4] "slow_mean"           "package base"        "x"                  
#> [7] "extra"
```

## Steps too expensive to redo by accident

With `on_change = "stop"`, a change gives an error instead of a new run,
and the saved value stays. The error says what changed, and has a class
to catch it by:

``` r
x <- 1:30
tryCatch(
  cached("mean_x", slow_mean(x), dir = dir, on_change = "stop"),
  cached_stop = function(e) e$changed
)
#> [1] "x"
```

`rerun = TRUE` runs the step on purpose. If the change cannot affect the
result, name it in `keep`. The saved value then counts as up to date,
and `cached_info()` shows what was kept:

``` r
x <- as.numeric(1:20) # the same numbers, stored in another way
cached("mean_x", slow_mean(x), dir = dir, keep = "x")
#> mean_x: kept, although this changed: x.
#> mean_x: loaded from cache (computed 2026-12-30 00:37, took 1 secs).
#> [1] 10.5
```

`cached_changed()` only compares. It gives the names of what changed,
and nothing when the saved value is up to date:

``` r
slow_mean <- function(x) mean(x)
cached_changed("mean_x", slow_mean(x), dir = dir)
#> [1] "slow_mean"
```

## Random numbers

With `seed`, a step gives the same random numbers each time, and the
random numbers after it continue as if the step was not there:

``` r
cached("draw", rnorm(2), dir = dir, seed = 1)
#> draw: computed (took 0 secs).
#> [1] -0.6264538  0.1836433
```

## What it does not follow

Options other than `mc.cores`, files the code reads, environment
variables and the working folder are not part of the key. Pass the ones
a result depends on in `extra`, for example
`extra = list(options("contrasts"), tools::md5sum("data.csv"))`. See
`?cached` for the full list.

Functions from packages count by the version of their package. To look
inside a package, such as your own while you work on it, name it in
`follow`, as in `follow = "mypackage"`: its functions then count by
their code, and the packages they use by their versions.

A package that is only used by a function inside a list does not count
by its version. Name it in `extra`, as in
`extra = packageVersion("stats")`.

## Keep the cache folder private

A cache file can hold more than the value shows. A fitted model or a
formula can carry the raw data it was made with, and messages can hold
file paths. So when `cached()` creates the cache folder, it adds a
`.gitignore` file that keeps everything in that folder out of Git. To
commit the cache on purpose, edit or delete that file.

This does not cover a folder that existed already, files that are
already in Git, or other ways of sharing, such as Dropbox or a zip file.

## Related work

The idea combines
[depcache](https://CRAN.R-project.org/package=depcache) (hashing code
with its dependencies), xfun’s `cache_rds()` (named files) and
[targets](https://docs.ropensci.org/targets/) (following functions).
cached is for scripts and notebooks where a full pipeline is more than
you need.

## Citation

``` r
citation("cached")
To cite package 'cached' in publications use:

  Kloppenburg D (2026). _cached: Cache Slow Steps Until Their Code or
  Data Change_. R package version 0.2.0.9000,
  <https://github.com/dm-k1/cached>.

A BibTeX entry for LaTeX users is

  @Manual{,
    title = {cached: Cache Slow Steps Until Their Code or Data Change},
    author = {D.M. Kloppenburg},
    year = {2026},
    note = {R package version 0.2.0.9000},
    url = {https://github.com/dm-k1/cached},
  }
```

## AI statement

I used Claude (Claude Code) to help write, test and review the code and
the documentation. I checked and tested every change before it was
merged.
