test_that("a value without an environment keeps the key it always had", {
  # saved results are found by these; do not change them without need
  expect_identical(cache_hash(1:3), rlang::hash(1:3))
  expect_identical(cache_hash(quote(x[, 1])), rlang::hash(quote(x[, 1])))
  # code with a reference to its source
  block <- parse(text = "f({ x })", keep.source = TRUE)[[1]]
  expect_identical(
    cache_hash(block),
    rlang::hash(quote(f({
      x
    })))
  )
  with_attributes <- list(
    factor(c("a", "b")),
    as.Date("2020-01-01"),
    matrix(1:4, 2),
    c(a = 1)
  )
  for (value in with_attributes) {
    key <- rlang::hash(list(value, attributes(value)))
    expect_identical(cache_hash(value), key, label = class(value)[[1]])
  }
})

test_that("the same value made again has the same hash", {
  # Each has an environment of its own the second time, as in a new session
  data <- data.frame(x = c(1, 2, 3, 4), y = c(2, 1, 4, 3))
  make <- list(
    environment = function() list2env(list(a = 1)),
    formula = function() y ~ x,
    model = function() stats::lm(y ~ x, data),
    "model by do.call()" = function() do.call("lm", list(y ~ x, data)),
    quosure = function() rlang::quo(x + y),
    "function in a list" = function() list(function(x) x),
    "call with a function" = function() as.call(list(function(x) x, 1)),
    "expression with a function" = function() {
      as.expression(list(function(x) x))
    },
    "attribute of a number" = function() structure(1, home = environment())
  )
  for (kind in names(make)) {
    first <- cache_hash(make[[kind]]())
    expect_identical(cache_hash(make[[kind]]()), first, label = kind)
  }
})

test_that("a function from a package counts by its package and code", {
  # rlang::hash() of these differs in every session
  expect_identical(
    cache_content(list(stats::sd, sum), new.env())[[1]],
    list(
      list(deparse(stats::sd), "package stats"),
      list(deparse(sum), "package base")
    )
  )
})

test_that("a change inside a value changes its hash", {
  add <- function(n) function(x) x + n
  formula <- function(n) y ~ x + n
  active <- function(name) {
    env <- new.env()
    makeActiveBinding(name, function() stop("this must not run"), env)
    env
  }
  loop <- function(second) {
    a <- list2env(list(n = 1))
    b <- list2env(list(n = 1))
    list(a, b, if (second) b else a)
  }
  pairs <- list(
    "content of an environment" = list(
      list2env(list(a = 1)),
      list2env(list(a = 2))
    ),
    "name in an environment" = list(
      list2env(list(a = 1)),
      list2env(list(b = 1))
    ),
    "active binding" = list(active("a"), active("b")),
    "attribute of an environment" = list(
      structure(new.env(), unit = "cm"),
      structure(new.env(), unit = "mm")
    ),
    "named environment" = list(globalenv(), baseenv()),
    "which environment comes back" = list(loop(TRUE), loop(FALSE)),
    "variable of a function" = list(list(add(1)), list(add(2))),
    "variable of a formula" = list(formula(1), formula(2)),
    "code of a formula" = list(y ~ x, y ~ z),
    "attribute of a list" = list(
      structure(list(1), unit = "cm"),
      structure(list(1), unit = "mm")
    ),
    "attribute of a number" = list(
      structure(1, unit = "cm"),
      structure(1, unit = "mm")
    ),
    "number with an environment" = list(
      structure(1, home = new.env()),
      structure(2, home = new.env())
    )
  )
  for (kind in names(pairs)) {
    hashes <- vapply(pairs[[kind]], cache_hash, "")
    expect_false(hashes[[1]] == hashes[[2]], label = kind)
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
    fields <- list(n = "numeric")
    methods::setRefClass("CachedCounter", fields = fields)$new(n = n)
  }
  withr::defer(methods::removeClass("CachedCounter"))
  expect_identical(cache_hash(reference(1)), cache_hash(reference(1)))
  expect_false(cache_hash(reference(1)) == cache_hash(reference(2)))
})

test_that("an environment that holds itself ends", {
  make <- function() {
    loop <- new.env()
    loop$self <- loop
    local(get_self <- function() self, envir = loop)
    loop
  }
  expect_identical(cache_hash(make()), cache_hash(make()))
})

test_that("the pointer data.table keeps for itself does not count", {
  table <- function(pointer) {
    structure(list(x = 1), .internal.selfref = pointer)
  }
  # it differs in every session, and is a null pointer in a table from a file
  pointer <- getNamespace("stats")$C_rexp$address
  null <- methods::new("externalptr")
  expect_identical(cache_hash(table(pointer)), cache_hash(table(null)))
  # what a pointer elsewhere points to is not known
  other <- function(pointer) structure(list(x = 1), pointer = pointer)
  expect_false(cache_hash(other(pointer)) == cache_hash(other(null)))
  # the same name, but no pointer
  expect_false(cache_hash(table(1)) == cache_hash(table(2)))
})

test_that("cache_hash() leaves the value as it was", {
  formula <- y ~ x
  methods::setClass("CachedHome", representation(home = "environment"))
  withr::defer(methods::removeClass("CachedHome"))
  object <- methods::new("CachedHome", home = new.env())
  before <- list(formula, object)
  cache_hash(list(formula, object))
  cache_hash(object)
  expect_identical(list(formula, object), before)
  expect_true(methods::validObject(object))
  expect_s3_class(formula, "formula")
})
