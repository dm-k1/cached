#' What changed since a value was saved
#'
#' @description
#' `cached_changed()` compares a step with its saved value, in the same way as
#' [cached()], and gives the names of the parts that changed. It does not run
#' the code and saves nothing. Use it to see beforehand whether a slow step
#' would run again, or to check whether saved results are still up to date.
#'
#' Give it the same code and arguments as [cached()]: other code counts as a
#' change. `rerun`, `on_change` and `keep` do not matter for the comparison, so
#' they are not arguments here.
#'
#' @inheritParams cached
#' @param expr The code of the step. It is not run.
#' @return A character vector with the names of the parts that changed, as in
#'   the message of [cached()], such as `"x"`, `"the code"` or
#'   `"package stats"`. It is empty when [cached()] would load the value. When
#'   there is nothing to compare with it is `"no saved file"` or
#'   `"the saved file cannot be read"`. A message says it when every part
#'   changed and that can be due to another version of the rlang package.
#' @family caching
#' @export
#' @examples
#' dir <- file.path(tempdir(), "cached-changed-example")
#' x <- 1:10
#' cached_changed("mean_x", mean(x), dir = dir)
#'
#' cached("mean_x", mean(x), dir = dir)
#' cached_changed("mean_x", mean(x), dir = dir)
#'
#' x <- 1:20
#' cached_changed("mean_x", mean(x), dir = dir)
#'
#' unlink(dir, recursive = TRUE)
cached_changed <- function(
  name,
  expr,
  skip = NULL,
  extra = NULL,
  dir = getOption("cached.dir", "cache"),
  follow = NULL,
  seed = NULL
) {
  check_string(name, "name")
  check_string(dir, "dir")
  check_packages(follow, "follow")
  code <- substitute(expr)
  check_seed(seed, code)
  file <- file.path(dir, paste0(name, ".rds"))
  if (!file.exists(file)) {
    return("no saved file")
  }
  saved <- suppressWarnings(cache_read(file))
  if (is.null(saved)) {
    return("the saved file cannot be read")
  }
  env <- parent.frame()
  fingerprint <- cache_fingerprint(code, env, skip, follow, extra, seed)
  changed <- cache_changed_since(saved, fingerprint)
  note <- if (length(changed) > 0) cache_rlang_note(saved, fingerprint)
  if (!is.null(note)) {
    cli::cli_inform(c(i = "{note}"))
  }
  changed
}
