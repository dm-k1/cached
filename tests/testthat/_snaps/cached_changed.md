# the errors of cached_changed() name that function

    Code
      cached_changed("", 1)
    Condition
      Error in `cached_changed()`:
      ! `name` must be a single non-empty string.
    Code
      cached_changed("a", set.seed(1), seed = 1)
    Condition
      Error in `cached_changed()`:
      ! Use `seed` or `set.seed()` in the code, not both.

