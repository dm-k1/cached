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

test_that("a function or formula counts by the variables around it", {
  # n and unused are not in the nearest environment, but one further out
  add <- function(n, unused = 0) {
    helper <- function() n
    list(
      variable = (function() function(x) x + n)(),
      through_a_function = (function() function(x) x + helper())(),
      by_its_name = (function() function(x) do.call("helper", list()))(),
      inside_a_list = list((function() list(function(x) x + n))()),
      two_further = (function() (function() function(x) x + n)())(),
      formula = (function() y ~ x + n)()
    )
  }
  for (kind in names(add(1))) {
    hash <- cache_hash(add(1)[[kind]])
    expect_identical(cache_hash(add(1)[[kind]]), hash, label = kind)
    expect_false(cache_hash(add(2)[[kind]]) == hash, label = kind)
  }
  # only what is used counts
  expect_identical(cache_hash(add(1)$variable), cache_hash(add(1, 2)$variable))
  # not a variable that is hidden by a nearer one
  hidden <- function(n) (function(n) function(x) x + n)(1)
  expect_identical(cache_hash(hidden(1)), cache_hash(hidden(2)))
})

test_that("without variables further out, the key stays what it was", {
  add <- function(n) list(function(x) x + n, y ~ x + n)
  for (value in add(1)) {
    expect_length(cache_content(value, new.env()), 2)
  }
})

test_that("functions that find each other further out end", {
  make <- function(n) {
    even <- (function() function(x) if (x == 0) n else odd(x - 1))()
    odd <- (function() function(x) if (x == 0) 0 else even(x - 1))()
    list((function() function(x) even(x))())
  }
  expect_identical(cache_hash(make(1)), cache_hash(make(1)))
  expect_false(cache_hash(make(1)) == cache_hash(make(2)))
})

test_that("a function can be made where an argument is not given, or with ...", {
  make <- function(a, b, ...) function(x) x
  expect_identical(cache_hash(make(1)), cache_hash(make(1)))
  hashes <- c(
    cache_hash(make(1)),
    cache_hash(make(1, 2)),
    cache_hash(make(1, 2, 3)),
    cache_hash(make(1, 2, 4))
  )
  expect_length(unique(hashes), 4)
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

test_that("a function in a list counts by what it uses from a script", {
  local_global(cached_k = 1, cached_helper = script(function(x) x * cached_k))
  made <- list(
    variable = script(list(function(x) x + cached_k)),
    function_and_its_variable = script(list(function(x) cached_helper(x))),
    by_its_name = script(list(function(x) do.call("cached_helper", list(x)))),
    formula = script(y ~ cached_helper(x)),
    nested = script((function() list(function(x) x + cached_k))())
  )
  before <- vapply(made, cache_hash, "")
  expect_identical(vapply(made, cache_hash, ""), before)
  # skip leaves a name out
  skip <- list2env(list(cached_k = TRUE))
  skipped <- cache_hash(made$variable, skip)
  local_global(cached_k = 2)
  for (kind in names(made)) {
    expect_false(cache_hash(made[[kind]]) == before[[kind]], label = kind)
  }
  expect_identical(cache_hash(made$variable, skip), skipped)
})

test_that("a global variable with the name of a column or of package code", {
  local_global(cached_k = 1)
  column <- script(y ~ x + cached_k)
  # as made by a function of a package: it never uses the global one
  frame <- new.env(parent = asNamespace("stats"))
  in_package <- eval(quote(function(x) x + cached_k), frame)
  before <- c(cache_hash(column), cache_hash(list(in_package)))
  local_global(cached_k = 2)
  expect_identical(c(cache_hash(column), cache_hash(list(in_package))), before)
})

test_that("code counts without the references that RStudio keeps", {
  read <- function(text) {
    eval(parse(text = text, keep.source = TRUE)[[1]], new.env())
  }
  code <- read("quote({ x + 1 })")
  expect_identical(cache_hash(code), cache_hash(read("\n\nquote({ x  +  1 })")))
  expect_false(cache_hash(code) == cache_hash(read("quote({ x + 2 })")))
})
