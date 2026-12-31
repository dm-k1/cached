# Cache the result of a slow step

`cached()` runs a block of code once and saves its value to
`<dir>/<name>.rds`. Later calls read the value from that file instead of
running the code again, until something the code depends on changes. A
fresh R session, or a notebook cell where only the plot changed, then
does not rerun the analysis.

As in the targets package, the dependencies are found by reading the
code (with codetools). The saved value is reused only while all of these
are unchanged:

- the code itself (comments and layout are ignored);

- the values of the variables it uses;

- the code of the functions it calls, and of the functions those call,
  also functions named by a string (as in `do.call("f")`);

- the S3 methods of those functions (functions named `generic.class`,
  such as `summary.myclass`) and their S4 methods (from
  [`methods::setMethod()`](https://rdrr.io/r/methods/setMethod.html));

- the versions of the packages whose functions it uses, and for a
  package installed from GitHub its commit;

- the random number generator kind, the `mc.cores` option and the R
  version (major and minor: after a small update, such as 4.6.1 to
  4.6.2, the saved value is loaded, and a message says with which R it
  was computed). To run a step again after every update of R, use
  `extra = getRversion()`;

- `seed`, or the random number state if there is no `seed` and the code
  does not call [`set.seed()`](https://rdrr.io/r/base/Random.html);

- `extra`: anything else, such as
  [`tools::md5sum()`](https://rdrr.io/r/tools/md5sum.html) of an input
  file.

When the value is computed again, a message names the parts that
changed. For steps too expensive to redo by accident, use
`on_change = "stop"`: a change then gives an error, and the saved value
stays. Use `keep` for a change that cannot affect the value, and
[`cached_changed()`](https://dm-k1.github.io/cached/reference/cached_changed.md)
to see what changed without running anything.

## Usage

``` r
cached(
  name,
  expr,
  rerun = FALSE,
  skip = NULL,
  extra = NULL,
  dir = getOption("cached.dir", "cache"),
  on_change = c("rerun", "stop"),
  follow = NULL,
  keep = NULL,
  seed = NULL
)
```

## Arguments

- name:

  Name of the step, used as the file name. Must be unique within `dir`.
  It can have a folder in it, as in `"models/first"`, if that folder
  exists in `dir`.

- expr:

  Code to run, usually a block in braces.

- rerun:

  If `TRUE`, run the code even if a saved value is up to date. Deleting
  the file has the same effect.

- skip:

  Names in the code that are not dependencies, such as column names used
  with non-standard evaluation.

- extra:

  Any other value the result depends on. The step reruns when it
  changes.

- dir:

  Folder for the cache files. Defaults to the `cached.dir` option, or
  `"cache"`.

- on_change:

  What to do when a saved value exists but something it depends on
  changed: run the code again (`"rerun"`), or give an error that names
  what changed and leave the file as it is (`"stop"`). With `"stop"`, a
  file that cannot be read gives an error too, instead of being
  replaced. The error has class `cached_stop` and fields `name`, `file`
  and `changed` (`NULL` for an unreadable file). `rerun = TRUE` runs the
  code in either case.

- follow:

  Names of packages to look inside, such as your own package under
  development. They must be installed.

- keep:

  Names of parts whose change does not matter, as the message gives
  them, such as `"package stats"` or `"the code"`. If nothing else
  changed, the saved value is loaded and counts as up to date from then
  on;
  [`cached_info()`](https://dm-k1.github.io/cached/reference/cached_info.md)
  shows what was kept. If something else changed too, `on_change`
  decides. While `keep` stays in the code, it accepts every later change
  of these parts too.

- seed:

  A whole number to set the random seed with before the code runs. Not
  together with [`set.seed()`](https://rdrr.io/r/base/Random.html) in
  the code.

## Value

The value of `expr`, computed or loaded.

## Details

- The printed output, messages and warnings of the code are saved with
  the value and shown again when it is loaded: first the output, then
  the messages and warnings, not interleaved.

- Variables assigned inside the braces stay there, and plots drawn
  inside them are not saved.

- For random numbers, use `seed`. The random numbers after the step then
  continue as if it was not there. With
  [`set.seed()`](https://rdrr.io/r/base/Random.html) inside the braces
  instead, the random number state after the code is saved, and restored
  on loading. Either way later code gets the same random numbers whether
  the step ran or was loaded.

- Give each step its own `name`: two steps with one name keep replacing
  each other's file.

- Names used as column names (non-standard evaluation, as in
  [`subset()`](https://rdrr.io/r/base/subset.html)) count as variables
  if a variable with that name exists. Leave them out with `skip`.

- A function inside a list or an object counts by its code, by the
  variables and functions it uses, by the versions of the packages it
  uses, and by the environment it was made in. `follow` does not look
  inside those packages.

- A formula counts by its code, by the functions it uses and the
  versions of their packages, and by the environment it was made in. The
  other names in it are mostly columns, so a variable in the global
  environment does not count: use `extra`.

- Environments, such as R6 and reference class objects, count by their
  content: changing a field reruns the step.

- Options other than `mc.cores` (such as `digits` or `contrasts`) are
  not followed. Pass the ones the result depends on in `extra`, as in
  `extra = options("contrasts")`. The same goes for files the code
  reads, environment variables and the working folder.

- Functions from packages count by the version of their package only, so
  an edit without a new version, or a package that such a function uses,
  goes unnoticed. Name the package in `follow` to look inside it. Its
  functions, their S3 and S4 methods and the variables they use then
  count as well as its version; of the other packages they use, the
  versions count. Compiled code, and what a package keeps while it is
  used, such as a counter, count by the version of the package only.

- An update of the rlang package from before 1.3.0 to 1.3.0 or newer
  changes how values are compared, so every step runs again, once. A
  message says so when this can be the reason.

- S3 methods only registered with
  [`registerS3method()`](https://rdrr.io/r/base/ns-internal.html), and
  not defined as `generic.class` in the calling environment or the
  global environment, are not followed.

- A cache file can hold more than the value shows, such as the raw data
  behind a fitted model or formula, and file paths in messages. When
  `cached()` creates the cache folder, it adds a `.gitignore` file that
  keeps everything in that folder out of Git. A folder that exists
  already is left as it is. This does not cover files that are already
  in Git, or other ways of sharing, such as Dropbox or a zip file.

The idea combines depcache (hashing code with its dependencies), xfun's
`cache_rds()` (named files, `rerun`) and targets (following functions).

## See also

[`cached_changed()`](https://dm-k1.github.io/cached/reference/cached_changed.md)
to compare without running, and
[`cached_info()`](https://dm-k1.github.io/cached/reference/cached_info.md)
to see when and with which R and packages a saved value was computed.

Other caching:
[`cached_changed()`](https://dm-k1.github.io/cached/reference/cached_changed.md),
[`cached_info()`](https://dm-k1.github.io/cached/reference/cached_info.md)

## Examples

``` r
dir <- file.path(tempdir(), "cached-example")
slow_mean <- function(x) {
  Sys.sleep(1)
  mean(x)
}
x <- 1:10

# computed and saved
cached("mean_x", slow_mean(x), dir = dir)
#> mean_x: computed (took 1 secs).
#> [1] 5.5
# loaded from the file
cached("mean_x", slow_mean(x), dir = dir)
#> mean_x: loaded from cache (computed 2026-12-31 12:52, took 1 secs).
#> [1] 5.5
# x changed: computed again
x <- 1:20
cached("mean_x", slow_mean(x), dir = dir)
#> mean_x: rerun, changed: x.
#> mean_x: computed (took 1 secs).
#> [1] 10.5

unlink(dir, recursive = TRUE)
```
