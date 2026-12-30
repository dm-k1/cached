test_that("cached() computes once, then loads", {
  dir <- local_cache()
  # count runs outside the variables the code uses, which would change the key
  withr::local_options(cached.test_runs = 0)
  count_run <- function() {
    options(cached.test_runs = getOption("cached.test_runs") + 1)
    42
  }
  expect_message(value <- cached("a", count_run()), "a: computed")
  expect_equal(value, 42)
  expect_equal(list.files(dir), "a.rds")
  expect_message(value <- cached("a", count_run()), "a: loaded")
  expect_equal(value, 42)
  expect_equal(getOption("cached.test_runs"), 1)

  expect_message(cached("a", count_run(), rerun = TRUE), "a: computed")
  expect_equal(getOption("cached.test_runs"), 2)
})

test_that("cached() runs again when something changed, and says what", {
  local_cache()
  x <- 1:3
  suppressMessages(cached("s", sum(x), extra = "v1"))
  x <- 1:4
  expect_message(value <- cached("s", sum(x), extra = "v1"), "changed: x\\.")
  expect_equal(value, 10)
  expect_message(cached("s", sum(x), extra = "v2"), "changed: extra\\.")
  expect_message(
    value <- cached("s", sum(x) + 1, extra = "v2"),
    "changed: the code\\."
  )
  expect_equal(value, 11)
})

test_that("a formula or a model made again does not run the step again", {
  local_cache()
  data <- data.frame(x = c(1, 2, 3, 4), y = c(2, 1, 4, 3))
  # each call makes them with an environment of their own, as a new session does
  make <- function() {
    formula <- y ~ x
    list(formula = formula, model = stats::lm(formula, data))
  }
  run <- function(made) {
    formula <- made$formula
    model <- made$model
    cached("fit", list(all.vars(formula), stats::coef(model)), extra = made)
  }
  suppressMessages(run(make()))
  expect_message(run(make()), "loaded")
})

test_that("skip leaves names out of the key", {
  local_cache()
  d <- data.frame(mpg = 1:3)
  mpg <- "a variable that is also a column name"
  suppressMessages(cached("k", subset(d, mpg > 1), skip = "mpg"))
  mpg <- "changed"
  expect_message(cached("k", subset(d, mpg > 1), skip = "mpg"), "loaded")
})

test_that("variables made in the code stay there", {
  local_cache()
  made <- "outside"
  value <- suppressMessages(cached("v", {
    made <- "inside"
    made
  }))
  expect_equal(value, "inside")
  expect_equal(made, "outside")
})

test_that("cached() shows output, messages and warnings again", {
  local_cache()
  noisy <- function() {
    cat("some output\n")
    message("a message")
    warning("a warning")
    1
  }
  # everything the step shows, without what cached() says itself
  shown <- function() {
    kept <- new.env()
    keep <- function(condition) {
      kept$told <- c(kept$told, conditionMessage(condition))
      tryInvokeRestart("muffleMessage")
      tryInvokeRestart("muffleWarning")
    }
    output <- utils::capture.output(
      withCallingHandlers(cached("n", noisy()), message = keep, warning = keep)
    )
    list(output = output, told = kept$told[!startsWith(kept$told, "n: ")])
  }
  first <- shown()
  expect_equal(first$output, c("some output", "[1] 1"))
  expect_equal(first$told, c("a message\n", "a warning"))
  expect_equal(shown(), first)
  expect_warning(suppressMessages(cached("n", noisy())), "a warning") |>
    expect_output("some output")
})

test_that("the random numbers after a step are the same when it is loaded", {
  local_cache()
  withr::local_seed(1)
  run <- function() {
    suppressMessages(cached("r", {
      set.seed(10)
      stats::runif(1)
    }))
  }
  run()
  after_compute <- stats::runif(1)
  run()
  expect_equal(stats::runif(1), after_compute)
})

test_that("a file that cannot be read counts as no file", {
  dir <- local_cache()
  writeLines("not an rds file", file.path(dir, "b.rds"))
  expect_message(value <- cached("b", 3), "computed")
  expect_equal(value, 3)
  expect_message(cached("b", 3), "loaded")
})

test_that("a save that fails gives the value, a warning and no loose files", {
  dir <- local_cache()
  # a file cannot replace a folder that is not empty
  dir.create(file.path(dir, "w.rds", "in the way"), recursive = TRUE)
  suppressMessages(cached("w", 4, rerun = TRUE)) |>
    expect_equal(4) |>
    expect_warning("cannot rename") |> # from R, with the reason
    expect_warning("could not save")
  expect_equal(list.files(dir), "w.rds")
})

test_that("on_change = \"stop\" stops instead of running the code again", {
  dir <- local_cache()
  file <- file.path(dir, "stop.rds")
  x <- 1
  run <- function(...) cached("stop", x, on_change = "stop", ...)
  # without a file it computes, and an unchanged step loads
  expect_message(run(), "computed")
  expect_message(run(), "loaded")

  before <- tools::md5sum(file)
  x <- 2
  error <- expect_error(run(), class = "cached_stop")
  expect_equal(error$name, "stop")
  expect_equal(error$file, file)
  expect_equal(error$changed, "x")
  expect_equal(tools::md5sum(file), before)

  # an explicit rerun wins
  expect_message(value <- run(rerun = TRUE), "computed")
  expect_equal(value, 2)
})

test_that("on_change = \"stop\" does not replace a file it cannot read", {
  dir <- local_cache()
  file <- file.path(dir, "b.rds")
  writeLines("not an rds file", file)
  error <- expect_error(
    cached("b", 3, on_change = "stop"),
    class = "cached_stop"
  )
  expect_null(error$changed)
  expect_equal(readLines(file), "not an rds file")
  expect_message(cached("b", 3, on_change = "stop", rerun = TRUE), "computed")
})

test_that("the errors of cached() say what is wrong and what to do", {
  withr::local_dir(withr::local_tempdir())
  withr::local_options(cached.dir = NULL) # the default folder: cache
  expect_snapshot(error = TRUE, {
    cached(c("a", "b"), 1)
    cached("", 1)
    cached("a", 1, dir = NA)
    cached("a", 1, on_change = "other")
    cached("a", 1, follow = 1)
    cached("a", 1, follow = c("stats", "notapackage"))
    cached("a", 1, keep = TRUE)
    cached("a", 1, seed = 7.5)
    cached("a", set.seed(1), seed = 1)
  })
  expect_equal(list.files(), character())

  x <- 1
  suppressMessages(cached("a", x))
  x <- 2
  writeLines("not an rds file", "cache/b.rds")
  expect_snapshot(error = TRUE, {
    cached("a", x, on_change = "stop")
    cached("b", x, on_change = "stop")
    cached("models/a", 1)
  })
})

test_that("cached() keeps a cache folder it creates out of Git", {
  dir <- file.path(withr::local_tempdir(), "new", "cache")
  ignore <- file.path(dir, ".gitignore")
  suppressMessages(cached("a", 1, dir = dir))
  expect_true("*" %in% readLines(ignore))

  # deleted on purpose: it does not come back
  unlink(ignore)
  suppressMessages(cached("b", 2, dir = dir))
  expect_false(file.exists(ignore))
})

test_that("a run starts only when the result can be saved", {
  dir <- local_cache()
  ran <- FALSE
  expect_error(cached("models/a", ran <<- TRUE), "does not exist")
  expect_false(ran)
  expect_equal(list.files(dir), character())
  dir.create(file.path(dir, "models"))
  suppressMessages(cached("models/a", 1))
  expect_message(cached("models/a", 1), "loaded")

  skip_on_os("windows")
  skip_if(Sys.info()[["user"]] == "root")
  Sys.chmod(file.path(dir, "models"), "555")
  withr::defer(Sys.chmod(file.path(dir, "models"), "755"))
  expect_error(cached("models/b", ran <<- TRUE), "cannot save")
  expect_false(ran)
})

test_that("with a seed, a step leaves the random numbers as they were", {
  local_cache()
  withr::local_seed(1)
  expected <- withr::with_seed(5, stats::rnorm(2))
  before <- .Random.seed
  run <- function(...) {
    suppressMessages(cached("s", stats::rnorm(2), seed = 5, ...))
  }
  expect_equal(run(), expected)
  expect_identical(.Random.seed, before)
  expect_message(
    value <- cached("s", stats::rnorm(2), seed = 5),
    "loaded"
  )
  expect_equal(value, expected)
  expect_identical(.Random.seed, before)

  # also after an error, and when no random number was drawn yet
  expect_error(cached("e", stop(stats::rnorm(1)), seed = 5))
  expect_identical(.Random.seed, before)
  rm(".Random.seed", envir = globalenv())
  expect_equal(run(rerun = TRUE), expected)
  expect_false(exists(".Random.seed", globalenv(), inherits = FALSE))
})

test_that("keep accepts the changes it names, and no others", {
  dir <- local_cache()
  x <- 1
  y <- 1
  run <- function(...) cached("k", c(x, y), ...)
  suppressMessages(run())
  x <- 2
  expect_message(value <- run(keep = "x"), "kept, although this changed: x")
  expect_equal(value, c(1, 1))
  # from then on it is not a change any more, also without keep
  expect_message(run(), "loaded")
  # nor is what it was computed with
  x <- 1
  expect_message(run(), "loaded")

  x <- 3
  y <- 3
  expect_error(run(keep = "x", on_change = "stop"), class = "cached_stop")
  suppressMessages(expect_message(
    value <- run(keep = "x"),
    "rerun, changed: x and y"
  ))
  expect_equal(value, c(3, 3))
  expect_equal(nrow(cached_info("k")$kept), 0)

  # rerun wins, and keep does nothing without a change
  expect_message(run(keep = "x"), "loaded")
  x <- 4
  expect_equal(suppressMessages(run(keep = "x", rerun = TRUE)), c(4, 3))
})

test_that("keep goes before on_change = \"stop\"", {
  local_cache()
  x <- 1
  suppressMessages(cached("k", x))
  x <- 2
  expect_message(cached("k", x, on_change = "stop", keep = "x"), "kept")
})

# A cache file as if it was saved with an older rlang, whose hashes were
# different. `parts`: which ones; packages count by their version.
fake_older_rlang <- function(file, parts = NULL) {
  saved <- readRDS(file)
  if (is.null(parts)) {
    parts <- grep(
      "^package ",
      names(saved$fingerprint),
      value = TRUE,
      invert = TRUE
    )
  }
  saved$fingerprint[parts] <- "another hash"
  saved$session$loadedOnly$rlang$Version <- "1.2.0"
  saved$session$otherPkgs$rlang <- NULL
  saveRDS(saved, file)
}

test_that("a run says it when another version of rlang can be the reason", {
  dir <- local_cache()
  file <- file.path(dir, "r.rds")
  x <- 1
  run <- function(...) cached("r", c(x, stats::sd(1:3)), seed = 1, ...)
  note <- "rlang package changed from 1.2.0 to"
  suppressMessages(run())
  fake_older_rlang(file)
  expect_message(cached_changed("r", c(x, stats::sd(1:3)), seed = 1), note)
  expect_error(run(on_change = "stop"), note, class = "cached_stop")
  suppressMessages(expect_message(run(), note))
  expect_no_message(suppressMessages(run()), message = note)

  # not when a part is the same: then the hashes are too
  fake_older_rlang(file, "x")
  messages <- capture_messages(run())
  expect_match(messages[[1]], "changed: x.", fixed = TRUE)
  expect_no_match(messages, "rlang")

  # after keep, the key is from the present rlang
  fake_older_rlang(file)
  changed <- suppressMessages(cached_changed(
    "r",
    c(x, stats::sd(1:3)),
    seed = 1
  ))
  suppressMessages(run(keep = changed))
  saved <- readRDS(file)
  saved$fingerprint[changed] <- "another hash"
  expect_null(cache_rlang_note(saved, fake_key(quote(x), seed = 1)))
  # nor for a file from before the session was kept
  saved$session <- NULL
  saved$rlang <- NULL
  expect_null(cache_rlang_note(saved, fake_key(quote(x), seed = 1)))
})

test_that("a value from another small version of R is loaded, and says so", {
  dir <- local_cache()
  file <- file.path(dir, "r.rds")
  run <- function(...) cached("r", stats::sd(1:3), seed = 1, ...)
  suppressMessages(run())
  expect_no_match(capture_messages(run()), "Computed with")

  # as if it was computed with a small version that does not exist
  small <- function(version) sub("[0-9]+$", "99", version)
  saved <- readRDS(file)
  packages <- c("package base", "package stats")
  saved$fingerprint[packages] <- lapply(saved$fingerprint[packages], small)
  saved$session$R.version$minor <- small(saved$session$R.version$minor)
  saveRDS(saved, file)
  before <- tools::md5sum(file)
  messages <- capture_messages(run(on_change = "stop"))
  expect_match(messages[[1]], "loaded from cache")
  expect_match(messages[[1]], "Computed with R [0-9.]+[.]99, this is R [0-9.]+")
  expect_equal(tools::md5sum(file), before)
  # comparing only gives what changed
  expect_silent(changed <- cached_changed("r", stats::sd(1:3), seed = 1))
  expect_equal(changed, character())

  # not known for a file from before the session was kept
  saved$session <- NULL
  saveRDS(saved, file)
  expect_no_match(capture_messages(run()), "Computed with")
})
