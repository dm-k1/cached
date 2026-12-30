# What changed since a value was saved

`cached_changed()` compares a step with its saved value, in the same way
as [`cached()`](https://dm-k1.github.io/cached/reference/cached.md), and
gives the names of the parts that changed. It does not run the code and
saves nothing. Use it to see beforehand whether a slow step would run
again, or to check whether saved results are still up to date.

Give it the same code and arguments as
[`cached()`](https://dm-k1.github.io/cached/reference/cached.md): other
code counts as a change. `rerun`, `on_change` and `keep` do not matter
for the comparison, so they are not arguments here.

## Usage

``` r
cached_changed(
  name,
  expr,
  skip = NULL,
  extra = NULL,
  dir = getOption("cached.dir", "cache"),
  follow = NULL,
  seed = NULL
)
```

## Arguments

- name:

  Name of the step, used as the file name. Must be unique within `dir`.
  It can have a folder in it, as in `"models/first"`, if that folder
  exists in `dir`.

- expr:

  The code of the step. It is not run.

- skip:

  Names in the code that are not dependencies, such as column names used
  with non-standard evaluation.

- extra:

  Any other value the result depends on. The step reruns when it
  changes.

- dir:

  Folder for the cache files. Defaults to the `cached.dir` option, or
  `"cache"`.

- follow:

  Names of packages to look inside, such as your own package under
  development. They must be installed.

- seed:

  A whole number to set the random seed with before the code runs. Not
  together with [`set.seed()`](https://rdrr.io/r/base/Random.html) in
  the code.

## Value

A character vector with the names of the parts that changed, as in the
message of
[`cached()`](https://dm-k1.github.io/cached/reference/cached.md), such
as `"x"`, `"the code"` or `"package stats"`. It is empty when
[`cached()`](https://dm-k1.github.io/cached/reference/cached.md) would
load the value. When there is nothing to compare with it is
`"no saved file"` or `"the saved file cannot be read"`. A message says
it when every part changed and that can be due to another version of the
rlang package.

## See also

Other caching:
[`cached()`](https://dm-k1.github.io/cached/reference/cached.md),
[`cached_info()`](https://dm-k1.github.io/cached/reference/cached_info.md)

## Examples

``` r
dir <- file.path(tempdir(), "cached-changed-example")
x <- 1:10
cached_changed("mean_x", mean(x), dir = dir)
#> [1] "no saved file"

cached("mean_x", mean(x), dir = dir)
#> mean_x: computed (took 0 secs).
#> [1] 5.5
cached_changed("mean_x", mean(x), dir = dir)
#> character(0)

x <- 1:20
cached_changed("mean_x", mean(x), dir = dir)
#> [1] "x"

unlink(dir, recursive = TRUE)
```
