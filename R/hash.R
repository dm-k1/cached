# Hashes of values and functions that stay the same in a new session

# Hash of the code of functions: their arguments and body, without the
# attributes that S4 methods carry
cache_function_hash <- function(functions) {
  rlang::hash(lapply(functions, function(f) {
    list(deparse(formals(f)), deparse(body(f)))
  }))
}

# rlang::hash() of an environment depends on its address, which changes
# with every session and not with its content. Hash a copy in which each
# environment is replaced by its content. `seen` is the one of
# cache_dependencies(), for the names to skip.
cache_hash <- function(value, seen = NULL) {
  visited <- new.env()
  visited$seen <- seen
  rlang::hash(cache_content(value, visited))
}

# The value with its environments (also inside lists, attributes and function
# environments) replaced by their content. `visited` holds the environments, and
# the variables around functions, met so far. A value without any stays as it
# is, so keys saved earlier stay valid.
cache_content <- function(value, visited) {
  if (is.environment(value)) {
    return(cache_environment_content(value, visited))
  }
  if (is.function(value)) {
    package <- cache_function_package(value)
    home <- if (is.null(package)) {
      cache_content(environment(value), visited)
    } else {
      paste("package", package)
    }
    names <- if (is.null(package)) cache_find_names(value)[[1]]$names
    around <- cache_around_content(names, environment(value), visited)
    return(c(list(deparse(value), home), around))
  }
  if (typeof(value) == "externalptr") {
    # What a pointer points to cannot be read, so it counts as changed in every
    # new session. Only a null pointer is always the same.
    null <- identical(value, methods::new("externalptr"))
    return(if (null) "null pointer" else value)
  }

  attrs <- cache_attributes(value)
  around <- NULL
  made_in <- attrs[[".Environment"]]
  if (inherits(value, "formula") && is.environment(made_in)) {
    names <- unique(all.names(value))
    around <- cache_around_content(names, made_in, visited, formula = TRUE)
  }
  if (is.list(value) || is.pairlist(value)) {
    value <- lapply(unclass(value), cache_content, visited = visited)
  } else if (cache_has_address(value)) {
    # rlang::hash() would follow the address, so take the value apart
    attributes(value) <- NULL
    if (is.call(value) || is.expression(value)) {
      value <- lapply(as.list(value), cache_content, visited = visited)
    }
  } else if (is.null(attrs)) {
    return(value)
  }
  if (!is.null(attrs)) {
    attrs <- lapply(attrs, cache_content, visited = visited)
  }
  c(list(value, attrs), around)
}

# The content of an environment is only what is in it, while a function or
# formula can also use what is in the ones around it, when it was made by a
# function inside a function. This gives the variables of those environments
# that are used, as a list of one list; NULL if there are none, so keys saved
# earlier stay valid.
#
# What is in the global environment counts too, but not for code of a package:
# there it would be found by accident. For a formula only functions count: its
# other names are mostly columns, which a variable can share its name with.
cache_around_content <- function(names, env, visited, formula = FALSE) {
  if (length(names) == 0) {
    return(NULL)
  }
  in_package <- isNamespace(topenv(env))
  content <- list()
  for (name in names) {
    home <- cache_find_home(name, env)
    if (is.null(home) || isTRUE(visited$seen[[name]])) {
      next
    }
    if (identical(home, globalenv())) {
      if (in_package || (formula && !is.function(cache_get(name, home)))) {
        next
      }
    } else if (identical(home, env) || nzchar(environmentName(home))) {
      next
    }
    # functions can find each other this way, so each variable is taken once
    variable <- list(name, home)
    visit <- which(vapply(visited$variables, identical, NA, variable))
    if (length(visit) > 0) {
      content[[name]] <- paste("variable seen", visit)
    } else {
      visited$variables <- c(visited$variables, list(variable))
      content[[name]] <- cache_content(cache_get(name, home), visited)
    }
  }
  if (length(content) > 0) list(content)
}

# A named environment (global, package, namespace) as its name, another one as
# a list of its content. One met before becomes a reference to its first visit,
# so cycles, such as R6 methods in the object they belong to, end.
cache_environment_content <- function(env, visited) {
  name <- environmentName(env)
  if (nzchar(name)) {
    return(paste("environment", name))
  }
  visit <- which(vapply(visited$envs, identical, NA, env))
  if (length(visit) > 0) {
    return(paste("environment seen", visit))
  }
  visited$envs <- c(visited$envs, env)

  names <- sort(ls(env, all.names = TRUE))
  content <- lapply(names, function(name) {
    if (bindingIsActive(name, env)) {
      return("active binding")
    }
    cache_content(cache_get(name, env), visited)
  })
  list(names, content, cache_content(cache_attributes(env), visited))
}

# What R keeps with code when the option keep.source is on, as in RStudio
cache_source_attributes <- c("srcref", "srcfile", "wholeSrcref")

# Does the rlang::hash() of a value depend on an address: is there an
# environment, function or pointer in it, also in its attributes or, for code,
# in one of its parts? References to source code do not count: rlang::hash()
# leaves them out.
cache_has_address <- function(value) {
  if (is.environment(value) || is.function(value)) {
    return(TRUE)
  }
  if (typeof(value) == "externalptr") {
    return(TRUE)
  }
  attrs <- attributes(value)
  parts <- attrs[!names(attrs) %in% cache_source_attributes]
  if (is.recursive(value)) {
    parts <- c(parts, as.list(unclass(value)))
  }
  any(vapply(parts, cache_has_address, NA))
}

# The attributes, without what differs in every session and says nothing about
# the content: the pointers that data.table and S4 classes keep for themselves,
# and the references to source code
cache_attributes <- function(value) {
  attrs <- attributes(value)
  own <- names(attrs) %in% c(".internal.selfref", "versionKey")
  pointer <- vapply(attrs, typeof, "") == "externalptr"
  source <- names(attrs) %in% cache_source_attributes
  attrs[!(own & pointer) & !source]
}
