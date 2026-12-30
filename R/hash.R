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
# environment is replaced by its content.
cache_hash <- function(value) {
  rlang::hash(cache_content(value, new.env()))
}

# The value with its environments (also inside lists, attributes and function
# environments) replaced by their content. `visited` holds the environments met
# so far. A value without any stays as it is, so keys saved earlier stay valid.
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
    return(list(deparse(value), home))
  }
  if (typeof(value) == "externalptr") {
    # What a pointer points to cannot be read, so it counts as changed in every
    # new session. Only a null pointer is always the same.
    null <- identical(value, methods::new("externalptr"))
    return(if (null) "null pointer" else value)
  }

  attrs <- cache_attributes(value)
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
  list(value, attrs)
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
    cache_content(get(name, envir = env, inherits = FALSE), visited)
  })
  list(names, content, cache_content(cache_attributes(env), visited))
}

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
  parts <- attrs[!names(attrs) %in% c("srcref", "srcfile", "wholeSrcref")]
  if (is.recursive(value)) {
    parts <- c(parts, as.list(unclass(value)))
  }
  any(vapply(parts, cache_has_address, NA))
}

# The attributes, without the pointers that data.table and S4 classes keep for
# themselves: they differ in every session and say nothing about the content
cache_attributes <- function(value) {
  attrs <- attributes(value)
  own <- names(attrs) %in% c(".internal.selfref", "versionKey")
  pointer <- vapply(attrs, typeof, "") == "externalptr"
  attrs[!(own & pointer)]
}
