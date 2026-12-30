test_that("comments and layout do not count, the code does", {
  code <- function(text) str2lang(text)
  key <- fake_key(code("{ 1 + 1 }"))
  expect_equal(fake_key(code("{\n  # a comment\n  1 +\n    1\n}")), key)
  expect_equal(cache_changed(key, fake_key(code("{ 1 + 2 }"))), "the code")
})

test_that("cache_changed() names what is different, new or gone", {
  old <- list(same = 1, other = 1, gone = 1)
  new <- list(same = 1, other = 2, added = 1)
  expect_setequal(cache_changed(old, new), c("other", "gone", "added"))
  expect_equal(cache_changed(old, rev(old)), character())
})

test_that("the settings that can change results count", {
  key <- fake_key(quote(1))
  changed <- function() cache_changed(key, fake_key(quote(1)))
  expect_equal(changed(), character())
  withr::with_options(
    list(mc.cores = 17),
    expect_equal(changed(), "settings")
  )
  with_mocked_bindings(
    expect_equal(changed(), "settings"),
    cache_r_version = function() "0.1"
  )
  kind <- RNGkind()
  withr::defer(RNGkind(kind[[1]], kind[[2]], kind[[3]]))
  withr::local_preserve_seed()
  RNGkind("Wichmann-Hill")
  expect_contains(changed(), "settings")
})

test_that("a patch update of R does not count, a minor one does", {
  version <- function(minor) cache_r_version(list(major = "4", minor = minor))
  expect_equal(version("6.1"), "4.6")
  expect_equal(version("6.2"), "4.6")
  expect_equal(version("10.0"), "4.10")
  expect_equal(cache_r_version(), sub("[.][0-9]+$", "", getRversion()))
})

test_that("the random number state counts only without set.seed()", {
  withr::local_seed(1)
  free <- fake_key(quote(stats::runif(1)))
  fixed <- fake_key(quote({
    set.seed(3)
    stats::runif(1)
  }))
  set.seed(2)
  expect_equal(
    cache_changed(free, fake_key(quote(stats::runif(1)))),
    "random number state"
  )
  again <- fake_key(quote({
    set.seed(3)
    stats::runif(1)
  }))
  expect_equal(again, fixed)
})

test_that("functions count by code, defaults and the functions they call", {
  inner <- function(x = 1) x + 1
  outer <- function() inner()
  key <- fake_key(quote(outer()))
  changed <- function() cache_changed(key, fake_key(quote(outer())))
  inner <- function(x = 1) x + 2
  expect_equal(changed(), "inner")
  inner <- function(x = 2) x + 1
  expect_equal(changed(), "inner")
  outer <- function() 1 + 1
  expect_setequal(changed(), c("outer", "inner"))
})

test_that("closures with the same code count by their own variables", {
  make_adder <- function(n) function(x) x + n
  add_one <- make_adder(1)
  add_ten <- make_adder(10)
  code <- quote(add_one(0) + add_ten(0))
  key <- fake_key(code)
  expect_equal(fake_key(code), key)
  add_ten <- make_adder(20)
  expect_equal(cache_changed(key, fake_key(code)), "n (add_ten)")
})

test_that("functions named by a string count, other strings do not", {
  step <- function() 1
  label <- "a variable"
  code <- quote(do.call("step", list("label")))
  key <- fake_key(code)
  label <- "changed"
  expect_equal(fake_key(code), key)
  step <- function() 2
  expect_equal(cache_changed(key, fake_key(code)), "step")
})

test_that("S3 methods for the generics the code calls count", {
  thing <- structure(list(), class = "thing")
  summary.thing <- function(object, ...) 1
  key <- fake_key(quote(summary(thing)))
  summary.thing <- function(object, ...) 2
  expect_equal(
    cache_changed(key, fake_key(quote(summary(thing)))),
    "summary.thing"
  )
})

test_that("S3 methods count when the generic is called with :: or :::", {
  thing <- structure(list(), class = "thing")
  for (code in list(
    quote(stats::update(thing)),
    quote(stats:::update(thing))
  )) {
    helper <- function() 1
    update.thing <- function(object, ...) helper()
    # stands for any name that starts like the generic, but is no method
    update.count <- 1
    key <- fake_key(code)
    changed <- function() cache_changed(key, fake_key(code))
    update.count <- 2
    expect_equal(changed(), character())
    # the functions the method calls count too
    helper <- function() 2
    expect_equal(changed(), "helper")
    update.thing <- function(object, ...) 3
    expect_setequal(changed(), c("update.thing", "helper"))
  }
})

test_that("a :: call without a method of the user has only these parts", {
  x <- 1:3
  expect_setequal(
    names(fake_key(quote({
      set.seed(1)
      stats::median(x)
    }))),
    c("the code", "settings", "package stats", "package base", "x", "extra")
  )
})

test_that("S4 methods for the generics the code calls count", {
  where <- globalenv()
  methods::setClass(
    "CachedSquare",
    representation(side = "numeric"),
    where = where
  )
  withr::defer(methods::removeClass("CachedSquare", where = where))
  methods::setGeneric(
    "cached_area",
    function(shape) standardGeneric("cached_area"),
    where = where
  )
  withr::defer(methods::removeGeneric("cached_area", where = where))
  set_method <- function(definition) {
    methods::setMethod("cached_area", "CachedSquare", definition, where = where)
  }
  square <- methods::new("CachedSquare", side = 2)
  changed <- function() cache_changed(key, fake_key(quote(cached_area(square))))

  power <- 2
  set_method(function(shape) shape@side^power)
  key <- fake_key(quote(cached_area(square)))
  expect_equal(changed(), character())
  # what a method uses counts too
  power <- 3
  expect_equal(changed(), "power")
  power <- 2
  set_method(function(shape) 0 * shape@side^power)
  expect_equal(changed(), "cached_area")
})

test_that("a package counts by its version, and its commit if it has one", {
  library <- withr::local_tempdir()
  withr::local_libpaths(library, action = "prefix")
  fake_package <- function(...) {
    folder <- file.path(library, "cachedfake")
    dir.create(folder, showWarnings = FALSE)
    writeLines(
      c("Package: cachedfake", ...),
      file.path(folder, "DESCRIPTION")
    )
  }
  fake_package("Version: 1.0")
  expect_equal(cache_package_version("cachedfake"), "1.0")
  fake_package("Version: 1.0", "RemoteSha: abc")
  expect_equal(cache_package_version("cachedfake"), "1.0 abc")
})

test_that("follow looks inside the named packages, and no further", {
  skip_on_cran()
  local_test_packages()
  outer_fit <- getExportedValue("cachedouter", "outer_fit")
  original <- get("helper", envir = asNamespace("cachedouter"))
  for (code in list(quote(cachedouter::outer_fit(1)), quote(outer_fit(1)))) {
    expect_false(any(grepl("::|cachedinner", names(fake_key(code)))))

    key <- fake_key(code, follow = "cachedouter")
    # not in it: what is not reached, inside a package not named, or only state
    expect_setequal(
      grep("cached", names(key), value = TRUE),
      c(
        "cachedouter::outer_fit",
        "cachedouter::helper",
        "cachedouter::offset",
        "package cachedouter",
        "package cachedinner"
      )
    )
    edit_package("cachedouter", "helper", function(x) inner(x) + 1)
    expect_equal(
      cache_changed(key, fake_key(code, follow = "cachedouter")),
      "cachedouter::helper"
    )
    edit_package("cachedouter", "helper", original)

    # named as well: followed too, and the order of the names does not matter
    both <- c("cachedouter", "cachedinner")
    key <- fake_key(code, follow = both)
    expect_contains(names(key), c("cachedinner::inner", "cachedinner::deeper"))
    expect_equal(
      cache_changed(key, fake_key(code, follow = rev(both))),
      character()
    )
  }
})

test_that("follow counts the packages that a followed package uses", {
  skip_on_cran()
  local_test_packages()
  parts <- function(code) names(fake_key(code, follow = "cachedouter"))
  expect_contains(parts(quote(cachedouter::by_colon(1))), "package cachedinner")
  imported <- parts(quote(cachedouter::use_constant()))
  expect_contains(imported, "package cachedinner")
  expect_false("constant" %in% imported)
})

test_that("follow ends when functions call each other", {
  skip_on_cran()
  local_test_packages()
  key <- fake_key(quote(cachedouter::count_down(4)), follow = "cachedouter")
  expect_contains(
    names(key),
    c("cachedouter::count_down", "cachedouter::count_up")
  )
})

test_that("follow finds S3 methods inside the package and of the user", {
  skip_on_cran()
  local_test_packages()
  # base::summary() reaches summary.outer_thing(), and that update()
  thing <- getExportedValue("cachedouter", "new_thing")()
  code <- quote(base::summary(thing))
  key <- fake_key(code, follow = "cachedouter")
  changed <- function() {
    cache_changed(key, fake_key(code, follow = "cachedouter"))
  }
  expect_equal(changed(), character())
  edit_package("cachedouter", "update.outer_thing", function(object, ...) 2)
  expect_equal(changed(), "cachedouter::update.outer_thing")

  method <- "update.cached_user"
  assign(method, function(object, ...) 5, envir = globalenv())
  withr::defer(rm(list = method, envir = globalenv()))
  key <- fake_key(code, follow = "cachedouter")
  assign(method, function(object, ...) 6, envir = globalenv())
  expect_equal(changed(), method)
})

test_that("follow leaves out pointers to compiled code", {
  # stats::rexp() calls C_rexp, whose address differs in every session
  parts <- names(fake_key(quote(stats::rexp(1)), follow = "stats"))
  expect_true("stats::rexp" %in% parts)
  expect_false("stats::C_rexp" %in% parts)
})
