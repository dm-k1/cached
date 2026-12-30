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
      "export(count_calls, remember)",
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
      # these change what they keep, each time they are used
      "count_calls <- local({",
      "  count <- 0; list <- list(n = 0); step <- 1",
      "  function() { count <<- count + step; list$n[1] <<- count; count }",
      "})",
      "remember <- local({ store <- new.env(); function(x) assign('x', x, store) })",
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
