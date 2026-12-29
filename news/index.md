# Changelog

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
