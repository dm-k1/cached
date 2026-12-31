# Changelog

## cached (development version)

- The help pages and the README are checked as British English.

## cached 0.3.0

New:

- [`cached_changed()`](https://dm-k1.github.io/cached/reference/cached_changed.md)
  compares a step with its saved value and gives the names of the parts
  that changed, without running or saving anything.
- [`cached()`](https://dm-k1.github.io/cached/reference/cached.md) gains
  `keep`: names of parts whose change does not matter. The saved value
  is then loaded, and counts as up to date from then on.
  [`cached_info()`](https://dm-k1.github.io/cached/reference/cached_info.md)
  shows this as `kept`, and still gives the versions that the value was
  computed with.
- [`cached()`](https://dm-k1.github.io/cached/reference/cached.md) gains
  `seed`. The random number state before the step then does not matter,
  and the random numbers after it continue as if the step was not there.
- [`cached()`](https://dm-k1.github.io/cached/reference/cached.md) gives
  an error before it runs the code when it cannot save in the folder,
  for example with the name `"models/a"` without a folder `models`. It
  used to run the code first, and then gave a warning.
- When every part of a step changed and rlang has another version than
  the value was saved with, a message says that this can be the reason:
  a new version of rlang can change every key.

Runs again, once:

- [`cached()`](https://dm-k1.github.io/cached/reference/cached.md) no
  longer loads an old value after a change in:
  - a variable or function named `settings`, `extra`, `the code`,
    `the seed` or `random number state`. Most of these are also names of
    parts of the key, and the variable was left out;
  - a variable or function that is used by a function in a list or an
    object, and that is in the global environment or in a function
    around the one that made it. The same goes for a formula, but of the
    global environment only functions count for it;
  - a function whose result gets the same name in the code, as in
    `fit <- fit(data)`;
  - the version of a package that only a function in a list or an
    object, or a formula, uses;
  - the values in `...`, for code in a function that passes them on;
  - the variables of an S4 method, when three or more methods of one
    generic have the same code.

  Steps that use one of these run once more after updating, or give an
  error with `on_change = "stop"`. Their saved values can be out of
  date.
- Steps that use a formula, a fitted model such as
  [`lm()`](https://rdrr.io/r/stats/lm.html), a function from a package
  inside a list, a data.table, a reference class object, or code in a
  variable, as in `quote({ x })`, with the option `keep.source` on, no
  longer run again in every new R session. The saved results of such
  steps are computed once more after updating.
- A variable with the name of a function that a step calls, such as `t`
  for a step with `t(x)`, no longer counts as a change. As in R, only a
  function counts there, also one that is further out. The same goes for
  the name of an S3 method, such as `mean.x` for a step with
  [`mean()`](https://rdrr.io/r/base/mean.html). Only steps with such a
  variable run once more after updating.
- The order in which names are compared no longer follows the language
  setting of the computer. Steps that use an environment, or a function
  made in one, with names in upper and lower case can run once more
  after updating. The same goes for steps with several functions that
  each have a variable of the same name.
- Steps with `follow` no longer run again because a function in that
  package keeps a counter or other state of its own, as in cli and
  rlang. Steps that use such a function run once more after updating.
- All other saved values stay valid with rlang 1.3.0 or newer. An update
  from an older rlang changes every key.

Repaired:

- A small update of R, such as 4.6.1 to 4.6.2, no longer makes steps run
  again. When a value is loaded that was computed with another version
  of R, a message says so. Use `extra = getRversion()` to run a step
  again after every update.
- [`cached()`](https://dm-k1.github.io/cached/reference/cached.md) no
  longer gives an error for a function in a list or an object that was
  made where `...` or an argument without a value exists, such as in a
  ggplot2 plot.

## cached 0.2.0

- When [`cached()`](https://dm-k1.github.io/cached/reference/cached.md)
  creates the cache folder, it adds a `.gitignore` file that keeps the
  folder out of Git, because cache files can hold raw data and file
  paths. Folders that exist already are left as they are.
- [`cached_info()`](https://dm-k1.github.io/cached/reference/cached_info.md)
  gives the versions of the packages that the code uses, as `versions`.
  A package used with `::` is there too when it was not loaded yet. This
  also works for files that are saved already.
- [`cached()`](https://dm-k1.github.io/cached/reference/cached.md) gains
  `on_change`. With `on_change = "stop"`, a saved value whose code or
  data changed, or a file that cannot be read, gives an error of class
  `cached_stop` instead of running the code again. The file stays as it
  is. Use `rerun = TRUE` to run the code on purpose.
- [`cached()`](https://dm-k1.github.io/cached/reference/cached.md) gains
  `follow`: names of packages to look inside, so an edit to one of their
  functions counts without a new package version.
- S3 methods you define now also count when the generic is called with
  `::` or `:::`, as in `stats::update(x)`. Steps that call a generic
  this way and have such a method, or another function named
  `generic.something`, run once more after updating; all other saved
  values stay valid.

## cached 0.1.0

- First release, moved out of the dmk package.
  [`cached()`](https://dm-k1.github.io/cached/reference/cached.md) runs
  a block of code once and loads its saved value until something it
  depends on changes;
  [`cached_info()`](https://dm-k1.github.io/cached/reference/cached_info.md)
  shows when, and with which R and packages, a saved value was computed.
- The cache folder option is now `cached.dir` (it was `dmk.cache_dir`).
