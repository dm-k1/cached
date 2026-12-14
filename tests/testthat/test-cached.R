test_that("cached() computes once, then loads", {
  dir <- withr::local_tempdir()
  # count runs outside the variables the code uses, which would change
  # the fingerprint
  withr::local_options(cached.test_runs = 0)
  count_run <- function() {
    options(cached.test_runs = getOption("cached.test_runs") + 1)
    42
  }
  expect_message(value <- cached("a", count_run(), dir = dir), "computed")
  expect_equal(value, 42)
  expect_true(file.exists(file.path(dir, "a.rds")))
  expect_message(value <- cached("a", count_run(), dir = dir), "loaded")
  expect_equal(value, 42)
  expect_equal(getOption("cached.test_runs"), 1)
})

test_that("cached() reruns when a variable it uses changes", {
  dir <- withr::local_tempdir()
  x <- 1:3
  suppressMessages(cached("s", sum(x), dir = dir))
  x <- 1:4
  expect_message(value <- cached("s", sum(x), dir = dir), "changed: x")
  expect_equal(value, 10)
})

test_that("cached() follows the functions the code calls", {
  dir <- withr::local_tempdir()
  inner <- function() 1
  outer <- function() inner()
  suppressMessages(cached("f", outer(), dir = dir))
  inner <- function() 2
  expect_message(value <- cached("f", outer(), dir = dir), "changed: inner")
  expect_equal(value, 2)
})

test_that("cached() reruns when the code, extra or rerun change", {
  dir <- withr::local_tempdir()
  suppressMessages(cached("c", 1 + 1, dir = dir))
  expect_message(cached("c", 1 + 2, dir = dir), "the code")
  suppressMessages(cached("c", 1 + 2, extra = "v1", dir = dir))
  expect_message(cached("c", 1 + 2, extra = "v2", dir = dir), "extra")
  expect_message(
    cached("c", 1 + 2, extra = "v2", rerun = TRUE, dir = dir),
    "computed"
  )
})

test_that("cached() ignores comments and layout", {
  dir <- withr::local_tempdir()
  suppressMessages(cached(
    "l",
    {
      1 + 1
    },
    dir = dir
  ))
  expect_message(
    cached(
      "l",
      {
        # a comment
        1 +
          1
      },
      dir = dir
    ),
    "loaded"
  )
})

test_that("skip leaves names out of the dependencies", {
  dir <- withr::local_tempdir()
  d <- data.frame(mpg = 1:3)
  mpg <- "a variable that is also a column name"
  suppressMessages(cached("k", subset(d, mpg > 1), skip = "mpg", dir = dir))
  mpg <- "changed"
  expect_message(
    cached("k", subset(d, mpg > 1), skip = "mpg", dir = dir),
    "loaded"
  )
})

test_that("cached() replays output, messages and warnings", {
  dir <- withr::local_tempdir()
  noisy <- function() {
    cat("some output\n")
    message("a message")
    warning("a warning")
    1
  }
  expect_warning(
    expect_message(
      expect_output(cached("n", noisy(), dir = dir), "some output"),
      "a message"
    ),
    "a warning"
  )
  expect_warning(
    expect_message(
      expect_output(cached("n", noisy(), dir = dir), "some output"),
      "a message"
    ),
    "a warning"
  )
})

test_that("cached() restores the random number state", {
  dir <- withr::local_tempdir()
  withr::local_seed(1)
  suppressMessages(cached(
    "r",
    {
      set.seed(10)
      stats::runif(1)
    },
    dir = dir
  ))
  after_compute <- stats::runif(1)
  suppressMessages(cached(
    "r",
    {
      set.seed(10)
      stats::runif(1)
    },
    dir = dir
  ))
  expect_equal(stats::runif(1), after_compute)
})

test_that("cached() reruns without set.seed() when the state changed", {
  dir <- withr::local_tempdir()
  withr::local_seed(1)
  suppressMessages(cached("u", stats::runif(1), dir = dir))
  set.seed(2)
  expect_message(cached("u", stats::runif(1), dir = dir), "random number state")
})

test_that("an unreadable cache file counts as no file", {
  dir <- withr::local_tempdir()
  writeLines("not an rds file", file.path(dir, "b.rds"))
  expect_message(value <- cached("b", 3, dir = dir), "computed")
  expect_equal(value, 3)
})

test_that("cached() uses the cached.dir option", {
  dir <- withr::local_tempdir()
  withr::local_options(cached.dir = dir)
  suppressMessages(cached("o", 1))
  expect_true(file.exists(file.path(dir, "o.rds")))
})

test_that("cached() checks its arguments", {
  expect_error(cached(c("a", "b"), 1), "single non-empty string")
  expect_error(cached("", 1), "single non-empty string")
})

test_that("environments count by their content, not their address", {
  dir <- withr::local_tempdir()
  e <- new.env()
  e$a <- 1
  suppressMessages(cached("env", e$a, dir = dir))
  # a new environment with the same content, as in a new session
  e <- new.env()
  e$a <- 1
  expect_message(cached("env", e$a, dir = dir), "loaded")
  e$a <- 2
  expect_message(value <- cached("env", e$a, dir = dir), "changed: e")
  expect_equal(value, 2)
})

test_that("reference class fields count, and cycles end", {
  dir <- withr::local_tempdir()
  counter_class <- methods::setRefClass("Counter", fields = list(n = "numeric"))
  counter <- counter_class$new(n = 1)
  suppressMessages(cached("ref", counter$n, dir = dir))
  counter$n <- 2
  expect_message(cached("ref", counter$n, dir = dir), "changed: counter")

  # an environment that holds itself and a function made inside it
  loop <- new.env()
  loop$self <- loop
  local(get_self <- function() self, envir = loop)
  expect_message(cached("loop", 1, extra = loop, dir = dir), "computed")
  expect_message(cached("loop", 1, extra = loop, dir = dir), "loaded")
})

test_that("the key holds the R version without the patch number", {
  dir <- withr::local_tempdir()
  suppressMessages(cached("r", 1, dir = dir))
  saved <- readRDS(file.path(dir, "r.rds"))
  minor <- sub("[.].*", "", R.version$minor)
  settings <- list(
    RNGkind(),
    getOption("mc.cores"),
    paste0(R.version$major, ".", minor)
  )
  expect_equal(saved$fingerprint$settings, rlang::hash(settings))
})

test_that("closures with the same code count by their own variables", {
  dir <- withr::local_tempdir()
  make_adder <- function(n) function(x) x + n
  add_one <- make_adder(1)
  add_ten <- make_adder(10)
  suppressMessages(cached("closures", add_one(0) + add_ten(0), dir = dir))
  expect_message(
    cached("closures", add_one(0) + add_ten(0), dir = dir),
    "loaded"
  )
  add_ten <- make_adder(20)
  expect_message(
    value <- cached("closures", add_one(0) + add_ten(0), dir = dir),
    "changed: n \\(add_ten\\)"
  )
  expect_equal(value, 21)
})

test_that("functions named by a string count", {
  dir <- withr::local_tempdir()
  step <- function() 1
  suppressMessages(cached("string", do.call("step", list()), dir = dir))
  expect_message(cached("string", do.call("step", list()), dir = dir), "loaded")
  step <- function() 2
  expect_message(
    value <- cached("string", do.call("step", list()), dir = dir),
    "changed: step"
  )
  expect_equal(value, 2)
})

test_that("S3 methods for the generics the code calls count", {
  dir <- withr::local_tempdir()
  thing <- structure(list(), class = "thing")
  summary.thing <- function(object, ...) 1
  suppressMessages(cached("s3", summary(thing), dir = dir))
  expect_message(cached("s3", summary(thing), dir = dir), "loaded")
  summary.thing <- function(object, ...) 2
  expect_message(
    value <- cached("s3", summary(thing), dir = dir),
    "changed: summary.thing"
  )
  expect_equal(value, 2)
})

test_that("S4 methods for the generics the code calls count", {
  dir <- withr::local_tempdir()
  where <- globalenv()
  methods::setClass(
    "CachedSquare",
    representation(side = "numeric"),
    where = where
  )
  methods::setGeneric(
    "cached_area",
    function(shape) standardGeneric("cached_area"),
    where = where
  )
  withr::defer({
    methods::removeGeneric("cached_area", where = where)
    methods::removeClass("CachedSquare", where = where)
  })
  square <- methods::new("CachedSquare", side = 2)
  methods::setMethod(
    "cached_area",
    "CachedSquare",
    function(shape) shape@side^2,
    where = where
  )
  suppressMessages(cached("s4", cached_area(square), dir = dir))
  expect_message(cached("s4", cached_area(square), dir = dir), "loaded")
  methods::setMethod(
    "cached_area",
    "CachedSquare",
    function(shape) 0,
    where = where
  )
  expect_message(
    value <- cached("s4", cached_area(square), dir = dir),
    "changed: cached_area"
  )
  expect_equal(value, 0)
})

test_that("cached_info() reads the session and key of a cache file", {
  dir <- withr::local_tempdir()
  x <- 1:3
  suppressMessages(cached("info", sum(x), dir = dir))
  info <- cached_info("info", dir = dir)
  expect_equal(info$name, "info")
  expect_s3_class(info$computed, "POSIXct")
  expect_true("x" %in% info$parts)
  expect_s3_class(info$session, "sessionInfo")
  expect_equal(info$session$R.version$version.string, R.version$version.string)

  # a file saved before the session was kept
  saved <- readRDS(file.path(dir, "info.rds"))
  saved$session <- NULL
  saveRDS(saved, file.path(dir, "info.rds"))
  expect_null(cached_info("info", dir = dir)$session)
  expect_message(cached("info", sum(x), dir = dir), "loaded")

  expect_error(cached_info("missing", dir = dir), "No cache file")
})
