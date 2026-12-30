# the errors of cached_info() say what is wrong

    Code
      cached_info("missing")
    Condition
      Error in `cached_info()`:
      ! No cache file 'cache/missing.rds'.
    Code
      cached_info(1)
    Condition
      Error in `cached_info()`:
      ! `name` must be a single non-empty string.
    Code
      cached_info("a", dir = "")
    Condition
      Error in `cached_info()`:
      ! `dir` must be a single non-empty string.

