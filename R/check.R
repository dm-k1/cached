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
