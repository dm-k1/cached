# Changelog

## cached 0.1.0

- First release, moved out of the dmk package.
  [`cached()`](https://dm-k1.github.io/cached/reference/cached.md) runs
  a block of code once and loads its saved value until something it
  depends on changes;
  [`cached_info()`](https://dm-k1.github.io/cached/reference/cached_info.md)
  shows when, and with which R and packages, a saved value was computed.
- The cache folder option is now `cached.dir` (it was `dmk.cache_dir`).
