#' What a cache file was computed with
#'
#' @description
#' `cached_info()` reads a file saved by [cached()] without running
#' anything: when the value was computed, how long that took, which parts
#' its key holds, and the session it was computed in ([sessionInfo()]: R
#' version, platform, BLAS and LAPACK, and the versions of the loaded
#' packages). Use it to see which setup produced a saved result, for
#' example when a number differs between two runs of an analysis.
#'
#' The session is a record only: it is not part of the key, so updating a
#' package the code does not use does not rerun the step.
#'
#' `versions` has the packages the code uses, which are part of the key. A
#' package used with `::` is there too when it was not loaded yet, and so
#' not in the session.
#'
#' After a change was accepted with the `keep` argument of [cached()], `parts`
#' and `versions` still say what the value was computed with.
#'
#' @param name Name of the step, as given to [cached()].
#' @param dir Folder for the cache files. Defaults to the `cached.dir`
#'   option, or `"cache"`.
#' @return A list with `name`, `file`, `computed` (the start time),
#'   `duration`, `parts` (the names of the parts of the key), `versions`
#'   (the versions of the packages in the key, by package name; with
#'   the `RemoteSha` after a space when the package has one, such as the
#'   commit it was installed from), `kept` (a data frame with a row for each
#'   change that was accepted with `keep`: its `time` and the `part` that
#'   changed) and `session` (a `sessionInfo` object;
#'   `NULL` for files saved before version 0.1.0).
#' @family caching
#' @export
#' @examples
#' dir <- file.path(tempdir(), "cached-info-example")
#' x <- 1:10
#' cached("mean_x", mean(x), dir = dir)
#' info <- cached_info("mean_x", dir = dir)
#' info$computed
#' info$parts
#' info$versions
#' info$session
#'
#' unlink(dir, recursive = TRUE)
cached_info <- function(name, dir = getOption("cached.dir", "cache")) {
  check_string(name, "name")
  check_string(dir, "dir")
  file <- file.path(dir, paste0(name, ".rds"))
  if (!file.exists(file)) {
    cli::cli_abort("No cache file {.file {file}}.")
  }
  saved <- readRDS(file)
  # after a change that was kept, the key is not what it was computed with
  key <- saved$computed_with
  if (is.null(key)) {
    key <- saved$fingerprint
  }
  kept <- saved$kept
  if (is.null(kept)) {
    kept <- data.frame(time = saved$time[0], part = character())
  }
  packages <- grep("^package ", names(key), value = TRUE)
  versions <- vapply(key[packages], as.character, "")
  names(versions) <- sub("^package ", "", packages)
  list(
    name = name,
    file = file,
    computed = saved$time,
    duration = saved$duration,
    parts = names(key),
    versions = versions,
    kept = kept,
    # files saved before session info was kept have none
    session = saved$session
  )
}
