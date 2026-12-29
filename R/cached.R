#' Cache the result of a slow step
#'
#' @description
#' `cached()` runs a block of code once and saves its value to
#' `<dir>/<name>.rds`. Later calls read the value from that file instead of
#' running the code again, until something the code depends on changes. A
#' fresh R session, or a notebook cell where only the plot changed, then
#' does not rerun the analysis.
#'
#' As in the targets package, the dependencies are found by reading the
#' code (with codetools). The saved value is reused only while all of
#' these are unchanged:
#'
#' * the code itself (comments and layout are ignored);
#' * the values of the variables it uses;
#' * the code of the functions it calls, and of the functions those call,
#'   also functions named by a string (as in `do.call("f")`);
#' * the S3 methods of those functions (functions named `generic.class`,
#'   such as `summary.myclass`) and their S4 methods (from
#'   [methods::setMethod()]);
#' * the versions of the packages whose functions it uses, and for a
#'   package installed from GitHub its commit;
#' * the random number generator kind, the `mc.cores` option and the R
#'   version (major and minor: a patch update such as 4.6.1 to 4.6.2 keeps
#'   the saved values);
#' * the random number state, if the code does not call [set.seed()];
#' * `extra`: anything else, such as [tools::md5sum()] of an input file.
#'
#' When the value is computed again, a message names the parts that
#' changed. For steps too expensive to redo by accident, use
#' `on_change = "stop"`: a change then gives an error, and the saved value
#' stays.
#'
#' @details
#' * The printed output, messages and warnings of the code are saved with
#'   the value and shown again when it is loaded: first the output, then
#'   the messages and warnings, not interleaved.
#' * Variables assigned inside the braces stay there, and plots drawn
#'   inside them are not saved.
#' * Set the seed inside the braces. The random number state after the code
#'   is saved and restored on loading, so later code gets the same random
#'   numbers either way.
#' * Give each step its own `name`: two steps with one name keep replacing
#'   each other's file.
#' * Names used as column names (non-standard evaluation, as in [subset()])
#'   count as variables if a variable with that name exists. Leave them out
#'   with `skip`.
#' * Environments, such as R6 and reference class objects, count by their
#'   content: changing a field reruns the step.
#' * Options other than `mc.cores` (such as `digits` or `contrasts`) are
#'   not followed. Pass the ones the result depends on in `extra`, as in
#'   `extra = options("contrasts")`. The same goes for files the code
#'   reads, environment variables and the working folder.
#' * Functions from packages count by the version of their package only, so
#'   an edit without a new version, or a package that such a function uses,
#'   goes unnoticed. Name the package in `follow` to look inside it. Its
#'   functions, their S3 and S4 methods and the variables they use then
#'   count as well as its version; of the other packages they use, the
#'   versions count. Compiled code, and plain environments in which a package
#'   keeps its state, count by the version of the package only.
#' * S3 methods only registered with [registerS3method()], and not
#'   defined as `generic.class` in the calling environment or the global
#'   environment, are not followed.
#' * A cache file can hold more than the value shows, such as the raw data
#'   behind a fitted model or formula, and file paths in messages. When
#'   `cached()` creates the cache folder, it adds a `.gitignore` file that
#'   keeps everything in that folder out of Git. A folder that exists
#'   already is left as it is. This does not cover files that are already
#'   in Git, or other ways of sharing, such as Dropbox or a zip file.
#'
#' The idea combines depcache (hashing code with its dependencies), xfun's
#' `cache_rds()` (named files, `rerun`) and targets (following functions).
#'
#' @param name Name of the step, used as the file name. Must be unique
#'   within `dir`.
#' @param expr Code to run, usually a block in braces.
#' @param rerun If `TRUE`, run the code even if a saved value is up to date.
#'   Deleting the file has the same effect.
#' @param skip Names in the code that are not dependencies, such as column
#'   names used with non-standard evaluation.
#' @param extra Any other value the result depends on. The step reruns when
#'   it changes.
#' @param dir Folder for the cache files. Defaults to the `cached.dir`
#'   option, or `"cache"`.
#' @param on_change What to do when a saved value exists but something it
#'   depends on changed: run the code again (`"rerun"`), or give an error
#'   that names what changed and leave the file as it is (`"stop"`). With
#'   `"stop"`, a file that cannot be read gives an error too, instead of
#'   being replaced. The error has class `cached_stop` and fields `name`,
#'   `file` and `changed` (`NULL` for an unreadable file). `rerun = TRUE`
#'   runs the code in either case.
#' @param follow Names of packages to look inside, such as your own package
#'   under development. They must be installed.
#' @return The value of `expr`, computed or loaded.
#' @family caching
#' @seealso [cached_info()] to see when and with which R and packages a
#'   saved value was computed.
#' @export
#' @examples
#' dir <- file.path(tempdir(), "cached-example")
#' slow_mean <- function(x) {
#'   Sys.sleep(1)
#'   mean(x)
#' }
#' x <- 1:10
#'
#' # computed and saved
#' cached("mean_x", slow_mean(x), dir = dir)
#' # loaded from the file
#' cached("mean_x", slow_mean(x), dir = dir)
#' # x changed: computed again
#' x <- 1:20
#' cached("mean_x", slow_mean(x), dir = dir)
#'
#' unlink(dir, recursive = TRUE)

cached <- function(
  name,
  expr,
  rerun = FALSE,
  skip = NULL,
  extra = NULL,
  dir = getOption("cached.dir", "cache"),
  on_change = c("rerun", "stop"),
  follow = NULL
) {
  check_string(name, "name")
  check_string(dir, "dir")
  on_change <- rlang::arg_match(on_change)
  check_packages(follow, "follow")
  code <- substitute(expr)
  env <- parent.frame()
  file <- file.path(dir, paste0(name, ".rds"))
  fingerprint <- cache_fingerprint(code, env, skip, sort(unique(follow)))
  fingerprint$extra <- cache_hash(extra)

  # an unreadable file (e.g. from an older R version) counts as no file,
  # unless on_change = "stop"
  saved <- NULL
  if (file.exists(file)) {
    saved <- tryCatch(readRDS(file), error = function(e) NULL)
    if (is.null(saved) && !rerun && on_change == "stop") {
      cache_stop(name, file)
    }
  }
  if (!rerun && !is.null(saved)) {
    changed <- cache_changed(saved$fingerprint, fingerprint)
    if (length(changed) == 0) {
      cache_restore_seed(saved$seed)
      computed <- format(saved$time, "%Y-%m-%d %H:%M") # nolint: object_usage_linter. Used in the message.
      took <- saved$duration
      cli::cli_inform(
        "{name}: loaded from cache (computed {computed}, took {took})."
      )
      cache_replay(saved$output, saved$conditions)
      return(saved$value)
    }
    if (on_change == "stop") {
      cache_stop(name, file, changed)
    }
    cli::cli_inform("{name}: rerun, changed: {changed}.")
  }

  start <- Sys.time()
  # show the output while the code runs and keep a copy (split = TRUE),
  # and keep the messages and warnings without stopping them
  kept <- new.env()
  kept$conditions <- list()
  keep <- function(condition) {
    kept$conditions[[length(kept$conditions) + 1]] <- condition
  }
  output <- withCallingHandlers(
    utils::capture.output(
      value <- eval(code, new.env(parent = env)),
      split = TRUE
    ),
    message = keep,
    warning = keep
  )
  took <- format(round(Sys.time() - start, 1))
  cache_create_dir(dir)
  saved <- list(
    value = value,
    fingerprint = fingerprint,
    seed = get0(".Random.seed", envir = globalenv()),
    time = start,
    duration = took,
    output = output,
    conditions = kept$conditions,
    session = utils::sessionInfo()
  )
  # write to a temporary file first, so an interrupted save leaves no
  # broken cache file behind
  temporary <- tempfile(tmpdir = dir, fileext = ".rds")
  saveRDS(saved, temporary)
  if (!file.rename(temporary, file)) {
    unlink(temporary)
    cli::cli_warn("{name}: could not save the cache file {.file {file}}.")
  }
  cli::cli_inform("{name}: computed (took {took}).")
  value
}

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
#' @param name Name of the step, as given to [cached()].
#' @param dir Folder for the cache files. Defaults to the `cached.dir`
#'   option, or `"cache"`.
#' @return A list with `name`, `file`, `computed` (the start time),
#'   `duration`, `parts` (the names of the parts of the key), `versions`
#'   (the versions of the packages in the key, by package name; with
#'   the `RemoteSha` after a space when the package has one, such as the
#'   commit it was installed from) and `session` (a `sessionInfo` object;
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
  packages <- grep("^package ", names(saved$fingerprint), value = TRUE)
  versions <- vapply(saved$fingerprint[packages], as.character, "")
  names(versions) <- sub("^package ", "", packages)
  list(
    name = name,
    file = file,
    computed = saved$time,
    duration = saved$duration,
    parts = names(saved$fingerprint),
    versions = versions,
    # files saved before session info was kept have none
    session = saved$session
  )
}
