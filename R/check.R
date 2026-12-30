# Checks of arguments

# Errors unless x is one non-empty string.
check_string <- function(x, arg, call = rlang::caller_env()) {
  if (!rlang::is_string(x) || !nzchar(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a single non-empty string.",
      call = call
    )
  }
}

# Errors unless x is NULL or names of installed packages.
check_packages <- function(x, arg, call = rlang::caller_env()) {
  if (!is.null(x) && !rlang::is_character(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code NULL} or package names.",
      call = call
    )
  }
  missing <- x[!vapply(x, requireNamespace, NA, quietly = TRUE)]
  if (length(missing) > 0) {
    cli::cli_abort(
      "{.arg {arg}} names packages that are not installed: {.pkg {missing}}.",
      call = call
    )
  }
}

# Errors unless x is NULL or text.
check_names <- function(x, arg, call = rlang::caller_env()) {
  if (!is.null(x) && !(rlang::is_character(x) && !anyNA(x))) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code NULL} or names of parts that changed.",
      call = call
    )
  }
}

# Errors unless seed is NULL or one whole number that set.seed() can use, and
# the code sets no seed itself.
check_seed <- function(seed, code, call = rlang::caller_env()) {
  if (is.null(seed)) {
    return(invisible())
  }
  whole <- rlang::is_integerish(seed, n = 1, finite = TRUE)
  if (!whole || abs(seed) > .Machine$integer.max) {
    cli::cli_abort(
      "{.arg seed} must be {.code NULL} or one whole number.",
      call = call
    )
  }
  if ("set.seed" %in% all.names(code)) {
    cli::cli_abort(
      "Use {.arg seed} or {.fn set.seed} in the code, not both.",
      call = call
    )
  }
}
