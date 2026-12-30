# the errors of cached() say what is wrong and what to do

    Code
      cached(c("a", "b"), 1)
    Condition
      Error in `cached()`:
      ! `name` must be a single non-empty string.
    Code
      cached("", 1)
    Condition
      Error in `cached()`:
      ! `name` must be a single non-empty string.
    Code
      cached("a", 1, dir = NA)
    Condition
      Error in `cached()`:
      ! `dir` must be a single non-empty string.
    Code
      cached("a", 1, on_change = "other")
    Condition
      Error in `cached()`:
      ! `on_change` must be one of "rerun" or "stop", not "other".
    Code
      cached("a", 1, follow = 1)
    Condition
      Error in `cached()`:
      ! `follow` must be `NULL` or package names.
    Code
      cached("a", 1, follow = c("stats", "notapackage"))
    Condition
      Error in `cached()`:
      ! `follow` names packages that are not installed: notapackage.
    Code
      cached("a", 1, keep = TRUE)
    Condition
      Error in `cached()`:
      ! `keep` must be `NULL` or names of parts that changed.
    Code
      cached("a", 1, seed = 7.5)
    Condition
      Error in `cached()`:
      ! `seed` must be `NULL` or one whole number.
    Code
      cached("a", set.seed(1), seed = 1)
    Condition
      Error in `cached()`:
      ! Use `seed` or `set.seed()` in the code, not both.

---

    Code
      cached("a", x, on_change = "stop")
    Condition
      Error in `cached()`:
      ! a: not run again, changed: x.
      i To run it and replace the saved value, use `rerun = TRUE` or delete 'cache/a.rds'.
      i If the change cannot affect the value, name it in `keep`.
    Code
      cached("b", x, on_change = "stop")
    Condition
      Error in `cached()`:
      ! b: not run, the saved file cannot be read.
      i To run it and replace the saved value, use `rerun = TRUE` or delete 'cache/b.rds'.
    Code
      cached("models/a", 1)
    Condition
      Error in `cached()`:
      ! Not run: the folder 'cache/models' does not exist.
      i Create it, or use a `name` without a slash.

