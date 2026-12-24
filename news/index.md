# Changelog

## cached (development version)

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
