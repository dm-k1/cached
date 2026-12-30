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

test_that("a variable with the name of a part of the key counts too", {
  for (name in c("settings", "extra", "the code", "random number state")) {
    local({
      code <- as.name(name)
      assign(name, 1)
      key <- fake_key(code, environment(), extra = "file")
      assign(name, 2)
      new <- fake_key(code, environment(), extra = "file")
      expect_equal(cache_changed(key, new), paste(name, "(variable)"))
      # the part of the key itself still counts
      new <- fake_key(code, environment(), extra = "other file")
      expect_true("extra" %in% cache_changed(key, new))
    })
  }
  settings <- function() 1
  key <- fake_key(quote(settings()))
  settings <- function() 2
  new <- fake_key(quote(settings()))
  expect_equal(cache_changed(key, new), "settings (function)")
})

test_that("parts that would get the same name all count", {
  same <- list(a = "1", b = "2", a = "1")
  expect_equal(cache_unique_parts(same), list(a = "1", b = "2"))
  # all three, or a change from 1, 1, 3 to 1, 3, 3 would not be seen
  different <- list(a = "1", b = "2", a = "1", a = "3")
  expect_equal(
    cache_unique_parts(different),
    list(a = "1", b = "2", "a 2" = "1", "a 3" = "3")
  )
})

test_that("an argument that is not given can be in the code", {
  key <- function(a, b) fake_key(quote(if (missing(b)) a else a + b))
  expect_identical(key(1), key(1))
  expect_equal(cache_changed(key(1), key(1, 2)), "b")
  expect_equal(cache_changed(key(1), key(1, NULL)), "b")
})

test_that("the last number of R does not count for its own packages", {
  version <- function(base, stats = base, cli = "3.6.1") {
    list("package base" = base, "package stats" = stats, "package cli" = cli)
  }
  old <- version("4.6.1")
  expect_equal(cache_changed(old, version("4.6.2")), character())
  expect_equal(cache_changed(old, version("4.6.10")), character())
  expect_setequal(
    cache_changed(old, version("4.7.1")),
    c("package base", "package stats")
  )
  expect_equal(cache_changed(old, version("4.6.1", "5.6.1")), "package stats")
  # for other packages it does
  expect_equal(
    cache_changed(old, version("4.6.1", cli = "3.6.2")),
    "package cli"
  )
  # a package that is new or gone counts
  expect_equal(cache_changed(old[-2], version("4.6.2")), "package stats")
  expect_equal(cache_changed(old, version("4.6.2")[-2]), "package stats")
})

test_that("cache_r_packages has all packages that come with R", {
  installed <- rownames(utils::installed.packages(priority = "base"))
  expect_setequal(union(cache_r_packages, "tcltk"), union(installed, "tcltk"))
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

test_that("the values in ... count when the code uses them", {
  key <- function(...) fake_key(quote(sum(...)))
  expect_no_warning(before <- key(1, 2))
  expect_identical(key(1, 2), before)
  expect_equal(cache_changed(before, key(1, 3)), "...")
  expect_equal(cache_changed(before, key(1, b = 2)), "...")
  expect_equal(cache_changed(before, key()), "...")
  second <- function(...) fake_key(quote(..2))
  expect_equal(cache_changed(second(1, 2), second(1, 3)), "...")
  number <- function(...) fake_key(quote(...length()))
  expect_equal(cache_changed(number(1), number(1, 2)), "...")
  unused <- function(...) fake_key(quote(1 + 1))
  expect_identical(unused(1), unused(2))
})

test_that("with a seed, that counts and not the random number state", {
  withr::local_seed(1)
  key <- fake_key(quote(stats::runif(1)), seed = 1)
  stats::runif(1)
  expect_identical(fake_key(quote(stats::runif(1)), seed = 1L), key)
  other <- fake_key(quote(stats::runif(1)), seed = 2)
  expect_equal(cache_changed(key, other), "the seed")
})

test_that("skip also holds for a function in a list", {
  n <- 1
  functions <- list((function() function(x) x + n)())
  key <- function(skip) fake_key(quote(functions), skip = skip)
  counted <- key(NULL)
  skipped <- key("n")
  n <- 2
  expect_equal(cache_changed(counted, key(NULL)), "functions")
  expect_identical(key("n"), skipped)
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

test_that("a variable with the name of a function that is called", {
  # what changes when the variable does, and when the function does
  changes <- function(code) {
    local_global(cached_f = script(function(x) x + 1))
    in_front <- function(value) {
      home <- new.env(parent = globalenv())
      home$cached_f <- value
      fake_key(code, home)
    }
    key <- in_front(1)
    variable <- cache_changed(key, in_front(2))
    local_global(cached_f = script(function(x) x + 2))
    list(variable = variable, fn = cache_changed(key, in_front(1)))
  }
  second <- "cached_f (the code)"

  called <- changes(quote(cached_f(3)))
  expect_equal(called$variable, character())
  expect_equal(called$fn, "cached_f")
  both <- changes(quote(cached_f(cached_f)))
  expect_equal(both$variable, "cached_f")
  expect_equal(both$fn, second)
  # not called here, but lapply() and do.call() look for a function
  by_name <- changes(quote(lapply(1, cached_f)))
  expect_equal(by_name$variable, "cached_f")
  expect_equal(by_name$fn, second)
  by_string <- changes(quote(do.call("cached_f", list(3))))
  expect_equal(by_string$variable, "cached_f")
  expect_equal(by_string$fn, second)
})

test_that("a variable with the name of a package function that is called", {
  median <- 1
  called <- quote(median(3))
  key <- fake_key(called)
  expect_true("package stats" %in% names(key))
  median <- 2
  expect_identical(fake_key(called), key)
  for (code in expression(median(median), do.call("median", list(3)))) {
    expect_true(all(c("median", "package stats") %in% names(fake_key(code))))
  }
  # so for a function in a list, and a formula
  home <- list2env(list(median = 1), parent = globalenv())
  in_list <- list(eval(quote(function(x) median(x)), home))
  model <- eval(quote(y ~ median(median)), home)
  expect_true("package stats" %in% names(fake_key(quote(in_list))))
  expect_true("package stats" %in% names(fake_key(quote(model))))
  # used as a value, a package function with that name is there by accident
  expect_false("package stats" %in% names(fake_key(quote(median + 1))))
  # as before without the variable
  rm(median)
  expect_identical(fake_key(called), key)
})

test_that("a function counts when the code gives its result the same name", {
  local_global(
    cached_f = script(function(x) x + 1),
    cached_g = script(function() {
      cached_f <- cached_f(1)
      cached_f
    })
  )
  codes <- list(
    arrow = quote(cached_f <- cached_f(1)),
    # as text: Air would make it an arrow
    equals = str2lang("{ cached_f = cached_f(1) }"),
    loop = quote(
      for (cached_f in 1:2) {
        cached_f(1)
      }
    ),
    part = quote({
      cached_f <- list()
      cached_f$a <- cached_f(1)
    }),
    in_a_function = quote(cached_g()),
    inside = quote(sapply(1, function(i) cached_f <- cached_f(i)))
  )
  in_list <- list(script(function() cached_f <- cached_f(1)))
  before <- lapply(codes, fake_key, env = globalenv())
  list_before <- fake_key(quote(in_list))
  local_global(cached_f = script(function(x) x + 2))
  for (kind in names(codes)) {
    changed <- cache_changed(
      before[[kind]],
      fake_key(codes[[kind]], globalenv())
    )
    expect_equal(changed, "cached_f", label = kind)
  }
  expect_equal(cache_changed(list_before, fake_key(quote(in_list))), "in_list")
})

test_that("a function made in the code is not one from outside", {
  local_global(cached_f = script(function(x) x + 1))
  codes <- expression(
    {
      cached_f <- function(x) x
      cached_f(1)
    },
    (function(cached_f) cached_f(1))(sum)
  )
  for (code in codes) {
    expect_false("cached_f" %in% names(fake_key(code, globalenv())))
  }
})

test_that("a variable with the name of an S3 method does not count", {
  print.cached_x <- 1
  key <- fake_key(quote(print(3)))
  print.cached_x <- 2
  expect_identical(fake_key(quote(print(3))), key)
  used <- fake_key(quote(print(print.cached_x)))
  expect_true("print.cached_x" %in% names(used))
  # only R's own lookup of methods skips it: a function does count
  print.cached_x <- function(x, ...) 1
  expect_equal(cache_changed(key, fake_key(quote(print(3)))), "print.cached_x")
})

test_that("functions in a list look for a function too", {
  local_global(cached_f = 1, cached_g = script(function(x) x + 1))
  calls <- list(script(function(x) cached_f(cached_g(x))))
  key <- fake_key(quote(calls))
  local_global(cached_f = 2)
  expect_identical(fake_key(quote(calls)), key)
  # a variable in front of the function
  home <- list2env(list(cached_g = 1), parent = globalenv())
  shadowed <- list(eval(quote(function(x) cached_g(x)), home))
  key <- fake_key(quote(shadowed))
  local_global(cached_g = script(function(x) x + 2))
  expect_equal(cache_changed(key, fake_key(quote(shadowed))), "shadowed")
  # and a formula
  local_global(cached_f = script(function(x) x + 1))
  home <- list2env(list(cached_f = 1), parent = globalenv())
  model <- eval(quote(y ~ cached_f(x)), home)
  key <- fake_key(quote(model))
  local_global(cached_f = script(function(x) x + 2))
  expect_equal(cache_changed(key, fake_key(quote(model))), "model")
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

test_that("the variables of each S4 method count, also of the third", {
  where <- globalenv()
  classes <- c("CachedOne", "CachedTwo", "CachedThree")
  for (class in classes) {
    methods::setClass(class, representation(x = "numeric"), where = where)
  }
  withr::defer(
    for (class in classes) {
      methods::removeClass(class, where = where)
    }
  )
  methods::setGeneric(
    "cached_size",
    function(object) standardGeneric("cached_size"),
    where = where
  )
  withr::defer(methods::removeGeneric("cached_size", where = where))
  # methods with the same code, each with its own n
  set_method <- function(class, n) {
    force(n)
    size <- function(object) n
    methods::setMethod("cached_size", class, size, where = where)
  }
  for (class in classes) {
    set_method(class, 1)
  }
  for (class in classes) {
    key <- fake_key(quote(cached_size(1)))
    set_method(class, 2)
    changed <- cache_changed(key, fake_key(quote(cached_size(1))))
    expect_gt(length(changed), 0, label = class)
  }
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

test_that("the packages that a function in a value uses count", {
  packages <- function(value, ...) {
    parts <- names(fake_key(quote(value), environment(), ...))
    sub("package ", "", grep("^package ", parts, value = TRUE))
  }
  expect_equal(packages(list(1, "stats::sd")), character())
  local_global(cached_helper = script(function(x) tools::toTitleCase(x)))
  used <- list(
    with_colons = script(function(x) tools::toTitleCase(x)),
    through_a_function = script(function(x) cached_helper(x)),
    by_its_name = script(function(x) do.call("cached_helper", list(x))),
    itself = tools::toTitleCase,
    formula = script(y ~ tools::toTitleCase(x)),
    # made by a function of the package: its other packages do not count
    made_there = eval(
      quote(function(x) stats::sd(x)),
      new.env(parent = asNamespace("tools"))
    )
  )
  for (kind in names(used)) {
    found <- packages(list(used[[kind]]))
    expect_true("tools" %in% found, label = kind)
    expect_false("stats" %in% found, label = kind)
  }
  # reading an active binding would run its code
  home <- new.env(parent = globalenv())
  makeActiveBinding("n", function() stop("this must not run"), home)
  expect_no_error(packages(list(eval(quote(function() n), home))))
  # attached packages, and also in extra
  attached <- script(function(x) median(x))
  expect_setequal(packages(list(attached)), "stats")
  expect_setequal(packages(1, extra = list(attached)), "stats")
  expect_equal(packages(list(attached), skip = "median"), character())
})

test_that("a new version of a package that a function in a list uses counts", {
  local_test_packages()
  functions <- list(a = script(function(x) cachedinner::other(x)))
  key <- fake_key(quote(functions$a(1)))
  local_mocked_bindings(cache_package_version = function(package) "2.0")
  changed <- cache_changed(key, fake_key(quote(functions$a(1))))
  expect_setequal(changed, c("package base", "package cachedinner"))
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

test_that("follow leaves out what a function of the package keeps", {
  local_test_packages()
  code <- quote({
    cachedouter::count_calls()
    cachedouter::remember(1)
  })
  key <- fake_key(code, follow = "cachedouter")
  cachedouter::count_calls()
  cachedouter::remember(2)
  expect_identical(fake_key(code, follow = "cachedouter"), key)
  # but not what it only reads
  assign("step", 2, envir = environment(cachedouter::count_calls))
  new <- fake_key(code, follow = "cachedouter")
  expect_equal(cache_changed(key, new), "step")
})

test_that("cache_changed_names() finds what is changed with <<-", {
  code <- quote({
    x[, 1] # an argument that is not given
    if (a) {
      b <<- 1
    }
    names(d$e)[2] <<- f <- "g"
    lapply(1, function(h, i) j <<- h)
    "k" <<- 1
    1 ->> l
    m <- 1
  })
  expect_setequal(cache_changed_names(code), c("b", "d", "j", "k", "l"))
  expect_equal(cache_changed_names(quote(x)), character())
})

test_that("what a function of the user changes itself does count", {
  count <- 0
  count_calls <- function() count <<- count + 1
  key <- fake_key(quote(count_calls()))
  count_calls()
  new <- fake_key(quote(count_calls()))
  expect_equal(cache_changed(key, new), "count")
})

test_that("the key is the same with another language setting", {
  skip_on_os("windows") # other names for the languages
  made <- list2env(list(a = 1, B = 2, a_b = 3, ab = 4))
  add <- function(n) function() n
  a <- add(1)
  B <- add(2)
  print.a <- add(3)
  print.B <- add(4)
  key_in <- function(code, language) {
    withr::local_collate(language)
    skip_if(Sys.getlocale("LC_COLLATE") != language)
    key <- fake_key(code)
    key[order(names(key), method = "radix")] # parts are compared by name
  }
  for (code in expression(made, a() + B(), print(1))) {
    expect_identical(key_in(code, "C"), key_in(code, "en_US.UTF-8"))
  }
})

test_that("the keys of a few steps are the ones that are saved already", {
  skip_on_cran() # a new rlang should not stop this package there
  skip_if_not_installed("rlang", "1.3.0") # it changed every key
  # Made in environments that hold the same everywhere
  home <- list2env(list(n = 2), parent = globalenv())
  values <- list(
    number = 0.1,
    text = c("a", NA, "\u00e9"),
    data = data.frame(x = 1:3, g = factor(c("a", "b", "a"))),
    list = list(a = TRUE, day = as.Date("2026-01-01")),
    code = quote(x[, 1] + 2),
    f = eval(quote(function(x, y = 1) x * n + y), home),
    functions = list(eval(quote(function(x) x * n), home)),
    further = list(eval(quote(function(x) x * n), new.env(parent = home))),
    formula = eval(quote(y ~ x + n), home),
    environment = list2env(list(b = 1, B = 2))
  )
  steps <- lapply(names(values), as.name)
  steps[[6]] <- quote(f(1))
  env <- list2env(values, parent = globalenv())
  code <- as.call(c(as.name("list"), steps))
  key <- fake_key(code, env, extra = "file", seed = 1)
  # not here: R and its settings, and packages, which count by their version
  key <- key[!grepl("^settings$|^package ", names(key))]
  known <- c(
    "the code" = "fe7812b60ab2e4bc7cf8cf723541c18f",
    "the seed" = "d87e277f141617e763489e62a5df3130",
    number = "11fdb395ca8f78a94bf537fb24b3bde5",
    text = "c89552bf16577b27f943cbebcd5e5695",
    data = "9c4b29e5f075bf0b0fd357eb6e351eac",
    list = "69fd582f975106daca8be7c299d2f33a",
    code = "79f5a697b0f1c1d3da0bd478ffb333ce",
    f = "d8fdfed13c76f83bedc7d210c609277c",
    n = "8e4430c3a284960dd2d02aafc2c9331c",
    functions = "0c5a58a2123a09f24e37c0d98bcc2f99",
    further = "3169fc3c2eeec24727ca7facc03f9411",
    formula = "bdffed5af4366fec797475a9332ca14d",
    environment = "d341b6eb48b3a7e94a2fa422cde3f0bf",
    extra = "7b10f7e28b563318682ccce312d90164"
  )
  changed <- cache_changed(as.list(known), key)
  expect(
    length(changed) == 0,
    paste0(
      "Other keys than before for: ",
      toString(changed),
      ".\nThe saved steps of users will run again. Was that on purpose? ",
      "Then change the keys here, and say it in NEWS.\n",
      "If not, look for a change in this package or a new version of rlang."
    )
  )
})
