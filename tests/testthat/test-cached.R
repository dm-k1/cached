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

test_that("cached_info() gives the versions of the packages the code uses", {
  dir <- withr::local_tempdir()
  x <- 1:3
  suppressMessages(cached(
    "used",
    if (FALSE) cli::rule() else sum(x),
    dir = dir
  ))
  versions <- cached_info("used", dir = dir)$versions
  expect_type(versions, "character")
  expect_identical(versions[["cli"]], cache_package_version("cli"))
  expect_true("base" %in% names(versions))
  expect_false("x" %in% names(versions))

  # as it was saved, not as it is now; with a commit when there is one
  file <- file.path(dir, "used.rds")
  saved <- readRDS(file)
  saved$fingerprint[["package cli"]] <- "1.0 abc"
  saveRDS(saved, file)
  expect_identical(cached_info("used", dir = dir)$versions[["cli"]], "1.0 abc")

  saved$fingerprint <- saved$fingerprint["the code"]
  saveRDS(saved, file)
  expect_length(cached_info("used", dir = dir)$versions, 0)
})

test_that("on_change = \"stop\" stops instead of running the code again", {
  dir <- withr::local_tempdir()
  file <- file.path(dir, "stop.rds")
  withr::local_options(cached.test_runs = 0)
  helper <- function() {
    options(cached.test_runs = getOption("cached.test_runs") + 1)
    1
  }
  run <- function(...) {
    cached("stop", helper(), dir = dir, on_change = "stop", ...)
  }
  # without a file it computes, and an unchanged step loads
  expect_message(run(), "computed")
  expect_message(run(), "loaded")
  before <- readBin(file, "raw", file.size(file))

  helper <- function() {
    options(cached.test_runs = getOption("cached.test_runs") + 1)
    2
  }
  error <- expect_error(run(), class = "cached_stop")
  expect_match(conditionMessage(error), "stop: .*changed: helper")
  expect_match(conditionMessage(error), "rerun = TRUE", fixed = TRUE)
  expect_match(conditionMessage(error), "delete")
  expect_equal(error$name, "stop")
  expect_equal(basename(error$file), "stop.rds")
  expect_equal(error$changed, "helper")
  expect_equal(getOption("cached.test_runs"), 1)
  expect_identical(readBin(file, "raw", file.size(file)), before)
  expect_equal(list.files(dir), "stop.rds")

  # an explicit rerun wins
  expect_message(value <- run(rerun = TRUE), "computed")
  expect_equal(value, 2)
  expect_message(run(), "loaded")
  expect_error(
    cached("stop", helper(), dir = dir, on_change = "other"),
    "on_change"
  )
})

test_that("on_change = \"stop\" does not overwrite an unreadable file", {
  dir <- withr::local_tempdir()
  file <- file.path(dir, "b.rds")
  writeLines("not an rds file", file)
  expect_error(
    cached("b", 3, dir = dir, on_change = "stop"),
    "cannot be read",
    class = "cached_stop"
  )
  expect_equal(readLines(file), "not an rds file")
  expect_message(
    cached("b", 3, dir = dir, on_change = "stop", rerun = TRUE),
    "computed"
  )
})

test_that("S3 methods count when the generic is called with :: or :::", {
  dir <- withr::local_tempdir()
  thing <- structure(list(), class = "thing")
  helper <- function() 1
  update.thing <- function(object, ...) helper()
  # stands for any name that starts like the generic, but is no method
  update.count <- 1
  run2 <- function() cached("two", stats::update(thing), dir = dir)
  run3 <- function() cached("three", stats:::update(thing), dir = dir)
  for (run in list(run2, run3)) {
    helper <- function() 1
    update.thing <- function(object, ...) helper()
    suppressMessages(run())
    update.count <- update.count + 1
    expect_message(run(), "loaded")
    # the functions the method calls count too
    helper <- function() 2
    expect_message(value <- run(), "changed: helper")
    expect_equal(value, 2)
    update.thing <- function(object, ...) 3
    expect_message(value <- run(), "changed: .*update.thing")
    expect_equal(value, 3)
  }
})

test_that("a :: call without a method of the user keeps its key", {
  dir <- withr::local_tempdir()
  x <- 1:3
  suppressMessages(cached("key", stats::median(x), dir = dir))
  expect_setequal(
    setdiff(cached_info("key", dir = dir)$parts, "random number state"),
    c("the code", "settings", "package stats", "package base", "x", "extra")
  )
})

# Two small packages, installed in a temporary library: cachedouter, which
# imports from cachedinner
local_test_packages <- function(env = parent.frame()) {
  library <- withr::local_tempdir(.local_envir = env)
  source <- withr::local_tempdir()
  make <- function(package, description, namespace, code) {
    folder <- file.path(source, package)
    dir.create(file.path(folder, "R"), recursive = TRUE)
    writeLines(
      c(
        paste("Package:", package),
        "Version: 1.0",
        "Title: Test",
        "Description: Test.",
        "License: MIT",
        "Author: Test",
        "Maintainer: Test <test@example.com>",
        description
      ),
      file.path(folder, "DESCRIPTION")
    )
    writeLines(namespace, file.path(folder, "NAMESPACE"))
    writeLines(code, file.path(folder, "R", "code.R"))
    utils::install.packages(
      folder,
      lib = library,
      repos = NULL,
      type = "source",
      quiet = TRUE,
      INSTALL_opts = c("--no-docs", "--no-test-load")
    )
  }
  withr::local_libpaths(library, action = "prefix", .local_envir = env)
  make(
    "cachedinner",
    NULL,
    c("export(inner, other, constant)"),
    c(
      "inner <- function(x) deeper(x)",
      "deeper <- function(x) x",
      "other <- function(x) x",
      "constant <- 1"
    )
  )
  make(
    "cachedouter",
    "Imports: cachedinner, stats, tools",
    c(
      "export(outer_fit, by_colon, count_down, use_constant, new_thing)",
      "importFrom(cachedinner, inner, constant)",
      "importFrom(stats, update)",
      "S3method(update, outer_thing)",
      "S3method(summary, outer_thing)"
    ),
    c(
      "state <- new.env()",
      "offset <- 1",
      "outer_fit <- function(x) { state$n <- x; helper(x) + offset }",
      "helper <- function(x) inner(x)",
      "unused <- function() tools::toTitleCase('a')",
      "by_colon <- function(x) cachedinner::other(x)",
      "use_constant <- function() constant",
      "count_down <- function(n) if (n > 0) count_up(n - 1) else 0",
      "count_up <- function(n) if (n > 0) count_down(n - 1) else 0",
      "new_thing <- function() structure(list(), class = 'outer_thing')",
      "update.outer_thing <- function(object, ...) 1",
      "summary.outer_thing <- function(object, ...) update(object)"
    )
  )
  withr::defer(
    for (package in c("cachedouter", "cachedinner")) {
      if (package %in% loadedNamespaces()) {
        unloadNamespace(package)
      }
    },
    envir = env
  )
}

# Change an object inside an installed package
edit_package <- function(package, name, value) {
  namespace <- asNamespace(package)
  if (is.function(value)) {
    environment(value) <- namespace
  }
  unlockBinding(name, namespace)
  assign(name, value, envir = namespace)
}

test_that("follow looks inside the named packages, and no further", {
  skip_on_cran()
  local_test_packages()
  dir <- withr::local_tempdir()
  parts <- function(name) cached_info(name, dir = dir)$parts
  outer_fit <- getExportedValue("cachedouter", "outer_fit")

  runs <- list(
    colon = function(follow = "cachedouter") {
      cached("colon", cachedouter::outer_fit(1), dir = dir, follow = follow)
    },
    plain = function(follow = "cachedouter") {
      cached("plain", outer_fit(1), dir = dir, follow = follow)
    }
  )
  original <- get("helper", envir = asNamespace("cachedouter"))
  for (name in names(runs)) {
    run <- runs[[name]]
    suppressMessages(run(follow = NULL))
    expect_false(any(grepl("::|cachedinner", parts(name))))
    suppressMessages(run())
    expect_true(all(
      c(
        "cachedouter::outer_fit",
        "cachedouter::helper",
        "cachedouter::offset",
        "package cachedouter",
        "package cachedinner"
      ) %in%
        parts(name)
    ))
    # not reached, inside a package not named, or only state
    expect_false(any(grepl("tools|unused|deeper|::state", parts(name))))
    expect_message(run(), "loaded")

    edit_package("cachedouter", "helper", function(x) inner(x) + 1)
    expect_message(run(), "changed: cachedouter::helper")
    edit_package("cachedouter", "helper", original)

    # named as well: followed too
    suppressMessages(run(follow = c("cachedouter", "cachedinner")))
    expect_true(all(
      c("cachedinner::inner", "cachedinner::deeper") %in% parts(name)
    ))
    # the order of the names does not matter
    expect_message(run(follow = c("cachedinner", "cachedouter")), "loaded")
  }
})

test_that("follow tracks imported and :: packages, methods and recursion", {
  skip_on_cran()
  local_test_packages()
  dir <- withr::local_tempdir()
  parts <- function(name) cached_info(name, dir = dir)$parts
  follow <- "cachedouter"

  suppressMessages({
    cached("a", cachedouter::by_colon(1), dir = dir, follow = follow)
    cached("b", cachedouter::use_constant(), dir = dir, follow = follow)
    cached("c", cachedouter::count_down(4), dir = dir, follow = follow)
  })
  expect_true("package cachedinner" %in% parts("a"))
  expect_true("package cachedinner" %in% parts("b"))
  expect_false("constant" %in% parts("b"))
  expect_true(all(
    c("cachedouter::count_down", "cachedouter::count_up") %in% parts("c")
  ))

  # methods inside the followed package
  thing <- getExportedValue("cachedouter", "new_thing")()
  run <- function() {
    cached("d", base::summary(thing), dir = dir, follow = follow)
  }
  suppressMessages(run())
  expect_true(all(
    c(
      "cachedouter::summary.outer_thing",
      "cachedouter::update.outer_thing"
    ) %in%
      parts("d")
  ))
  expect_message(run(), "loaded")
  edit_package("cachedouter", "update.outer_thing", function(object, ...) 2)
  expect_message(
    value <- run(),
    "changed: cachedouter::update.outer_thing"
  )
  expect_equal(value, 2)
})

test_that("follow finds the user's methods for generics a package calls", {
  skip_on_cran()
  local_test_packages()
  dir <- withr::local_tempdir()
  thing <- structure(list(), class = c("cached_user", "outer_thing"))
  method <- "update.cached_user"
  assign(method, function(object, ...) 5, envir = globalenv())
  withr::defer(rm(list = method, envir = globalenv()))
  run <- function() {
    cached("user", summary(thing), dir = dir, follow = "cachedouter")
  }
  suppressMessages(expect_equal(run(), 5))
  assign(method, function(object, ...) 6, envir = globalenv())
  expect_message(value <- run(), "changed: update.cached_user")
  expect_equal(value, 6)
})

test_that("follow leaves out pointers to compiled code", {
  dir <- withr::local_tempdir()
  # stats::rexp() calls C_rexp, whose address differs in every session
  suppressMessages(cached("ptr", stats::rexp(1), dir = dir, follow = "stats"))
  parts <- cached_info("ptr", dir = dir)$parts
  expect_true("stats::rexp" %in% parts)
  expect_false("stats::C_rexp" %in% parts)
})

test_that("follow checks its packages", {
  dir <- withr::local_tempdir()
  expect_error(
    cached("p", 1, dir = dir, follow = c("stats", "notapackage")),
    "not installed: .*notapackage"
  )
  expect_error(cached("p", 1, dir = dir, follow = 1), "package names")
  expect_equal(list.files(dir), character())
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

test_that("cached() adds no .gitignore to a folder that exists already", {
  dir <- withr::local_tempdir()
  suppressMessages(cached("a", 1, dir = dir))
  expect_false(file.exists(file.path(dir, ".gitignore")))
})

test_that("the same value made in another session has the same hash", {
  # Made twice, each has an environment of its own, as in a new session
  data <- data.frame(x = c(1, 2, 3, 4), y = c(2, 1, 4, 3))
  make <- list(
    formula = function() y ~ x,
    model = function() stats::lm(y ~ x, data),
    "model by do.call()" = function() do.call("lm", list(y ~ x, data)),
    quosure = function() rlang::quo(x + y),
    "call with a function" = function() as.call(list(function(x) x, 1)),
    "attribute of a number" = function() structure(1, home = environment())
  )
  for (kind in names(make)) {
    expect_identical(
      cache_hash(make[[kind]]()),
      cache_hash(make[[kind]]()),
      label = kind
    )
  }
})

test_that("S4 and reference class objects count by their content", {
  methods::setClass("CachedHome", representation(home = "environment"))
  withr::defer(methods::removeClass("CachedHome"))
  s4 <- function(n) methods::new("CachedHome", home = list2env(list(n = n)))
  expect_identical(cache_hash(s4(1)), cache_hash(s4(1)))
  expect_false(cache_hash(s4(1)) == cache_hash(s4(2)))

  # the class is made again too, as in a new session
  reference <- function(n) {
    methods::setRefClass("CachedCounter", fields = list(n = "numeric"))$new(
      n = n
    )
  }
  withr::defer(methods::removeClass("CachedCounter"))
  expect_identical(cache_hash(reference(1)), cache_hash(reference(1)))
  expect_false(cache_hash(reference(1)) == cache_hash(reference(2)))
})

test_that("pointers in the attributes of data.table do not count", {
  # .internal.selfref differs in every session; read back it is a null pointer
  table <- function(pointer) {
    structure(list(x = 1), .internal.selfref = pointer, names = "x")
  }
  pointer <- getNamespace("stats")$C_rexp$address
  expect_identical(
    cache_hash(table(pointer)),
    cache_hash(table(methods::new("externalptr")))
  )
  # an attribute with that name that is no pointer does
  expect_false(cache_hash(table(1)) == cache_hash(table(2)))
})

test_that("a formula counts by its code and by what it can see", {
  make <- function(n) y ~ x + n
  expect_false(cache_hash(make(1)) == cache_hash(make(2)))
  expect_false(cache_hash(y ~ x) == cache_hash(y ~ z))
})
