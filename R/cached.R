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
#'   version (major and minor: after a small update, such as 4.6.1 to 4.6.2,
#'   the saved value is loaded, and a message says with which R it was
#'   computed). To run a step again after every update of R, use
#'   `extra = getRversion()`;
#' * `seed`, or the random number state if there is no `seed` and the code does
#'   not call [set.seed()];
#' * `extra`: anything else, such as [tools::md5sum()] of an input file.
#'
#' When the value is computed again, a message names the parts that
#' changed. For steps too expensive to redo by accident, use
#' `on_change = "stop"`: a change then gives an error, and the saved value
#' stays. Use `keep` for a change that cannot affect the value, and
#' [cached_changed()] to see what changed without running anything.
#'
#' @details
#' * The printed output, messages and warnings of the code are saved with
#'   the value and shown again when it is loaded: first the output, then
#'   the messages and warnings, not interleaved.
#' * Variables assigned inside the braces stay there, and plots drawn
#'   inside them are not saved.
#' * For random numbers, use `seed`. The random numbers after the step then
#'   continue as if it was not there. With [set.seed()] inside the braces
#'   instead, the random number state after the code is saved, and restored
#'   on loading. Either way later code gets the same random numbers whether
#'   the step ran or was loaded.
#' * Give each step its own `name`: two steps with one name keep replacing
#'   each other's file.
#' * Names used as column names (non-standard evaluation, as in [subset()])
#'   count as variables if a variable with that name exists. Leave them out
#'   with `skip`.
#' * A function inside a list or an object counts by its code, by the
#'   variables and functions it uses, and by the environment it was made in. A
#'   package that only such a function uses is not followed: name its version
#'   in `extra`, as in `extra = packageVersion("stats")`.
#' * A formula counts by its code, by the functions it uses, and by the
#'   environment it was made in. The other names in it are mostly columns, so a
#'   variable in the global environment does not count: use `extra`.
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
#'   versions count. Compiled code, and what a package keeps while it is used,
#'   such as a counter, count by the version of the package only.
#' * An update of the rlang package from before 1.3.0 to 1.3.0 or newer changes
#'   how values are compared, so every step runs again, once. A message says so
#'   when this can be the reason.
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
#'   within `dir`. It can have a folder in it, as in `"models/first"`, if that
#'   folder exists in `dir`.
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
#' @param keep Names of parts whose change does not matter, as the message
#'   gives them, such as `"package stats"` or `"the code"`. If nothing else
#'   changed, the saved value is loaded and counts as up to date from then on;
#'   [cached_info()] shows what was kept. If something else changed too,
#'   `on_change` decides. While `keep` stays in the code, it accepts every
#'   later change of these parts too.
#' @param seed A whole number to set the random seed with before the code
#'   runs. Not together with [set.seed()] in the code.
#' @return The value of `expr`, computed or loaded.
#' @family caching
#' @seealso [cached_changed()] to compare without running, and
#'   [cached_info()] to see when and with which R and packages a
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
  follow = NULL,
  keep = NULL,
  seed = NULL
) {
  check_string(name, "name")
  check_string(dir, "dir")
  on_change <- rlang::arg_match(on_change)
  check_packages(follow, "follow")
  check_names(keep, "keep")
  code <- substitute(expr)
  check_seed(seed, code)
  env <- parent.frame()
  file <- file.path(dir, paste0(name, ".rds"))
  fingerprint <- cache_fingerprint(code, env, skip, follow, extra, seed)

  if (!rerun && file.exists(file)) {
    saved <- cache_read(file)
    readable <- !is.null(saved)
    # NULL: not known, because the file cannot be read
    changed <- if (readable) cache_changed_since(saved, fingerprint)
    if (readable && length(changed) == 0) {
      cache_show(name, saved)
      return(saved$value)
    }
    if (readable && all(changed %in% keep)) {
      cache_keep(name, saved, fingerprint, changed, file, dir)
      cache_show(name, saved)
      return(saved$value)
    }
    note <- if (readable) cache_rlang_note(saved, fingerprint)
    if (on_change == "stop") {
      cache_stop(name, file, changed, note)
    }
    if (readable) {
      cli::cli_inform(c(
        "{name}: rerun, changed: {changed}.",
        i = if (!is.null(note)) "{note}"
      ))
    }
  }

  cache_check_save(file, dir)
  result <- cache_run(code, env, seed)
  result$fingerprint <- fingerprint
  result$session <- utils::sessionInfo()
  if (!cache_save(result, file, dir)) {
    cli::cli_warn("{name}: could not save the cache file {.file {file}}.")
  }
  cli::cli_inform("{name}: computed (took {result$duration}).")
  result$value
}

# What is in a cache file; NULL if it cannot be read, for example because it
# comes from a newer R version
cache_read <- function(file) {
  tryCatch(readRDS(file), error = function(e) NULL)
}

# The names of the parts that changed since a value was saved. After a change
# that was kept, the parts it was computed with are still right too.
cache_changed_since <- function(saved, fingerprint) {
  changed <- cache_changed(saved$fingerprint, fingerprint)
  computed_with <- saved$computed_with
  if (!is.null(computed_with)) {
    if (length(cache_changed(computed_with, fingerprint)) == 0) {
      return(character())
    }
  }
  changed
}

# rlang makes the hashes, and a new version can make other ones. Then every part
# changes at once, although the code is the same. This is a line that says so,
# or NULL if rlang is the same or something did not change. Package parts are
# versions and not hashes.
cache_rlang_note <- function(
  saved,
  fingerprint,
  now = cache_package_version("rlang")
) {
  before <- saved$rlang
  if (is.null(before)) {
    session <- saved$session
    before <- c(session$loadedOnly, session$otherPkgs)[["rlang"]]$Version
  }
  if (is.null(before) || sub(" .*", "", now) == sub(" .*", "", before)) {
    return(NULL)
  }
  parts <- intersect(names(saved$fingerprint), names(fingerprint))
  parts <- parts[!startsWith(parts, "package ")]
  if (!all(parts %in% cache_changed(saved$fingerprint, fingerprint))) {
    return(NULL)
  }
  paste0(
    "The rlang package changed from ",
    before,
    " to ",
    now,
    ". That can change every part, also when your code and data are the same."
  )
}

# Give a saved value the new key, and record which parts changed and what it
# was computed with
cache_keep <- function(name, saved, fingerprint, changed, file, dir) {
  if (is.null(saved$computed_with)) {
    saved$computed_with <- saved$fingerprint
  }
  saved$fingerprint <- fingerprint
  saved$rlang <- cache_package_version("rlang") # not the one in the session
  kept <- data.frame(time = Sys.time(), part = changed)
  saved$kept <- rbind(saved$kept, kept)
  if (!cache_save(saved, file, dir)) {
    cli::cli_warn("{name}: could not save in {.file {file}} what was kept.")
  }
  cli::cli_inform("{name}: kept, although this changed: {changed}.")
}

# Run the code in an environment of its own. Its output shows while it runs,
# and is kept with its messages and warnings, to show again later. With a seed
# the random number state is put back afterwards, so there is none to keep.
cache_run <- function(code, env, seed = NULL) {
  if (!is.null(seed)) {
    before <- get0(".Random.seed", envir = globalenv())
    on.exit(cache_restore_seed(before, remove = TRUE))
    set.seed(seed)
  }
  kept <- new.env()
  kept$conditions <- list()
  keep <- function(condition) {
    kept$conditions[[length(kept$conditions) + 1]] <- condition
  }
  start <- Sys.time()
  output <- withCallingHandlers(
    utils::capture.output(
      value <- eval(code, new.env(parent = env)),
      split = TRUE
    ),
    message = keep,
    warning = keep
  )
  list(
    value = value,
    seed = if (is.null(seed)) get0(".Random.seed", envir = globalenv()),
    time = start,
    duration = format(round(Sys.time() - start, 1)),
    output = output,
    conditions = kept$conditions
  )
}

# Errors if the result cannot be saved, before the code runs for nothing
cache_check_save <- function(file, dir, call = rlang::caller_env()) {
  cache_create_dir(dir)
  folder <- dirname(file)
  test <- tempfile(tmpdir = folder)
  on.exit(unlink(test))
  if (!dir.exists(folder)) {
    cli::cli_abort(
      c(
        "Not run: the folder {.file {folder}} does not exist.",
        i = "Create it, or use a {.arg name} without a slash."
      ),
      call = call
    )
  }
  if (!suppressWarnings(file.create(test))) {
    cli::cli_abort(
      "Not run: cannot save in the folder {.file {folder}}.",
      call = call
    )
  }
}

# Save to a temporary file first, so an interrupted save leaves no broken cache
# file. Returns whether it worked.
cache_save <- function(result, file, dir) {
  cache_create_dir(dir)
  temporary <- tempfile(tmpdir = dir, fileext = ".rds")
  on.exit(unlink(temporary))
  saveRDS(result, temporary)
  file.rename(temporary, file)
}

# Do again what running the code did, besides giving its value: the random
# number state after it, its output, and its messages and warnings
cache_show <- function(name, saved) {
  cache_restore_seed(saved$seed)
  when <- format(saved$time, "%Y-%m-%d %H:%M") # nolint: object_usage_linter.
  note <- cache_r_note(saved)
  cli::cli_inform(c(
    "{name}: loaded from cache (computed {when}, took {saved$duration}).",
    i = if (!is.null(note)) "{note}"
  ))
  cache_replay(saved$output, saved$conditions)
}

# A line that says with which other version of R a value was computed, or NULL if
# it is the same one or not known. A small update does not run a step again.
cache_r_note <- function(saved, now = as.character(getRversion())) {
  before <- saved$session$R.version
  if (is.null(before)) {
    return(NULL)
  }
  before <- paste(before$major, before$minor, sep = ".")
  if (before != now) {
    paste0("Computed with R ", before, ", this is R ", now, ".")
  }
}

# Error for on_change = "stop". changed is NULL if the file is unreadable.
cache_stop <- function(
  name,
  file,
  changed = NULL,
  note = NULL,
  call = rlang::caller_env()
) {
  problem <- "{name}: not run again, changed: {changed}."
  if (is.null(changed)) {
    problem <- "{name}: not run, the saved file cannot be read."
  }
  cli::cli_abort(
    c(
      problem,
      i = if (!is.null(note)) "{note}",
      i = paste(
        "To run it and replace the saved value, use {.code rerun = TRUE}",
        "or delete {.file {file}}."
      ),
      i = if (!is.null(changed)) {
        "If the change cannot affect the value, name it in {.arg keep}."
      }
    ),
    class = "cached_stop",
    name = name,
    file = file,
    changed = changed,
    call = call
  )
}

# Create the cache folder, with a .gitignore that ignores everything in it.
# A folder that exists already can hold other files, so it is left as it is.
cache_create_dir <- function(dir) {
  created <- dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (created) {
    writeLines(
      c("# Made by cached: cache files can hold raw data and file paths", "*"),
      file.path(dir, ".gitignore")
    )
  }
}

# Show the kept output, then the kept messages and warnings
cache_replay <- function(output, conditions) {
  if (length(output) > 0) {
    cat(output, sep = "\n")
  }
  for (condition in conditions) {
    if (inherits(condition, "warning")) {
      warning(conditionMessage(condition), call. = FALSE)
    } else {
      message(conditionMessage(condition), appendLF = FALSE)
    }
  }
}

# Put a random number state back. Without one, `remove` goes back to a session
# in which no random number was drawn yet.
cache_restore_seed <- function(seed, remove = FALSE) {
  global <- globalenv()
  if (!is.null(seed)) {
    global$.Random.seed <- seed
  } else if (remove) {
    rm(".Random.seed", envir = global)
  }
}
