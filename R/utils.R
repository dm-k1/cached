# Helpers for cached(): the key, hashing and replay.

# One hash per part the code depends on, named after that part
cache_fingerprint <- function(code, env, skip) {
  # R as major.minor: a patch update does not change results
  r_version <- paste(
    R.version$major,
    sub("[.].*", "", R.version$minor),
    sep = "."
  )
  settings <- list(RNGkind(), getOption("mc.cores"), r_version)
  parts <- list(
    "the code" = rlang::hash(deparse(code)),
    settings = rlang::hash(settings)
  )
  # without set.seed() in the code, its random numbers depend on the
  # random number state before it
  if (!"set.seed" %in% all.names(code)) {
    seed <- get0(".Random.seed", envir = globalenv())
    parts[["random number state"]] <- rlang::hash(seed)
  }
  wrapper <- function() NULL # the code as a function, for codetools
  body(wrapper) <- code
  environment(wrapper) <- env
  seen <- new.env() # names already handled, so each is hashed once
  for (name in skip) {
    assign(name, TRUE, envir = seen)
  }
  parts <- c(parts, cache_dependencies(wrapper, seen))
  parts[!duplicated(names(parts))]
}

# Variables and functions used by a function, followed into the functions
# it calls. Besides the names in the code, this takes strings that name a
# function (as in do.call("f")) and S3 methods of the functions called.
# Functions from packages count by their package version, S4 generics
# also by their methods. A name counts once per environment it is found
# in: two closures with the same code each count by their own variables,
# the second as "name (function)". Names not found (e.g. column names in
# subset()) are left out.
cache_dependencies <- function(fn, seen, owner = "the code") {
  env <- environment(fn)
  parts <- list()
  for (package in cache_used_packages(fn)) {
    parts <- c(parts, cache_package_part(package, seen))
  }
  names <- c(codetools::findGlobals(fn), cache_function_strings(fn, env))
  names <- unique(c(names, cache_s3_methods(names, env)))
  for (name in names) {
    home <- cache_binding_env(name, env)
    entry <- get0(name, envir = seen, inherits = FALSE)
    if (is.null(home) || isTRUE(entry)) {
      next
    }
    if (any(vapply(entry, identical, NA, home))) {
      next
    }
    label <- if (length(entry) == 0) name else paste0(name, " (", owner, ")")
    assign(name, c(as.list(entry), list(home)), envir = seen)
    value <- get(name, envir = home, inherits = FALSE)
    package <- cache_function_package(value)
    methods <- NULL
    if (methods::is(value, "genericFunction")) {
      methods <- cache_s4_methods(value)
      for (method in methods) {
        parts <- c(parts, cache_dependencies(method, seen, label))
      }
    }
    if (!is.null(package)) {
      parts <- c(parts, cache_package_part(package, seen))
      if (length(methods) > 0) {
        parts[[label]] <- cache_function_hash(methods)
      }
    } else if (is.function(value)) {
      parts[[label]] <- cache_function_hash(c(list(value), methods))
      parts <- c(parts, cache_dependencies(value, seen, label))
    } else {
      parts[[label]] <- cache_hash(value)
    }
  }
  parts
}

# The environment a name is bound in, seen from env; NULL if none
cache_binding_env <- function(name, env) {
  while (!identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) {
      return(env)
    }
    env <- parent.env(env)
  }
  NULL
}

# Hash of the code of functions: their arguments and body, without the
# attributes that S4 methods carry
cache_function_hash <- function(functions) {
  rlang::hash(lapply(functions, function(f) {
    list(deparse(formals(f)), deparse(body(f)))
  }))
}

# Strings in a function's code that name a function, as in do.call("f")
cache_function_strings <- function(fn, env) {
  text <- paste(deparse(fn), collapse = "\n")
  pattern <- "\"[[:alpha:].][[:alnum:]._]*\""
  found <- regmatches(text, gregexpr(pattern, text))[[1]]
  found <- unique(gsub("\"", "", found, fixed = TRUE))
  is_function <- vapply(
    found,
    function(name) exists(name, envir = env, mode = "function"),
    NA
  )
  found[is_function]
}

# Functions named generic.something, for each name, in the environments
# from env up to the global environment: the S3 methods R can dispatch to
# from code run in env. Methods only registered with registerS3method()
# are not found.
cache_s3_methods <- function(names, env) {
  candidates <- character()
  while (!identical(env, emptyenv())) {
    if (nzchar(environmentName(env)) && !identical(env, globalenv())) {
      break
    }
    candidates <- c(candidates, ls(env, all.names = TRUE))
    if (identical(env, globalenv())) {
      break
    }
    env <- parent.env(env)
  }
  found <- character()
  for (name in names) {
    found <- c(found, candidates[startsWith(candidates, paste0(name, "."))])
  }
  found
}

# Methods of an S4 generic that are not defined in a package, sorted by
# their signature
cache_s4_methods <- function(generic) {
  table <- methods::getMethodsForDispatch(generic)
  signatures <- sort(ls(table, all.names = TRUE))
  found <- mget(signatures, envir = table)
  found[vapply(found, function(m) is.null(cache_function_package(m)), NA)]
}

# The version of a package, as a part named "package <name>", the first
# time the package is met
cache_package_part <- function(package, seen) {
  key <- paste("package", package)
  if (exists(key, envir = seen, inherits = FALSE)) {
    return(list())
  }
  assign(key, TRUE, envir = seen)
  stats::setNames(list(cache_package_version(package)), key)
}

# Packages named with :: or ::: in a function's code
cache_used_packages <- function(fn) {
  text <- paste(deparse(fn), collapse = "\n")
  pattern <- "[[:alnum:].]+(?=:::?)"
  found <- regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1]]
  found <- unique(found)
  installed <- vapply(found, function(p) nzchar(system.file(package = p)), NA)
  found[installed]
}

# Package a function comes from, NULL if it is not a function from one
cache_function_package <- function(value) {
  if (is.primitive(value)) {
    return("base")
  }
  if (!is.function(value)) {
    return(NULL)
  }
  # Only functions defined directly in a namespace count as package code:
  # functions made in a script or test can sit in an environment whose
  # top level is a namespace too.
  home <- environment(value)
  if (!is.null(home) && isNamespace(home)) getNamespaceName(home) else NULL
}

# rlang::hash() of an environment depends on its address, which changes
# with every session and not with its content. Hash a copy in which each
# environment is replaced by its content.
cache_hash <- function(value) {
  rlang::hash(cache_content(value, new.env()))
}

# The value with its environments (also inside lists, attributes and
# function environments) replaced by lists of their content. Named
# environments (global, package, namespace) stay as their name; an
# environment met before becomes a reference to its first visit, so
# cycles, such as R6 methods in the object they belong to, end.
cache_content <- function(value, seen) {
  if (is.environment(value)) {
    name <- environmentName(value)
    if (nzchar(name)) {
      return(paste("environment", name))
    }
    envs <- get0("envs", envir = seen, inherits = FALSE, ifnotfound = list())
    for (i in seq_along(envs)) {
      if (identical(envs[[i]], value)) {
        return(paste("environment seen", i))
      }
    }
    assign("envs", c(envs, value), envir = seen)
    names <- sort(ls(value, all.names = TRUE))
    content <- lapply(names, function(name) {
      if (bindingIsActive(name, value)) {
        return("active binding")
      }
      cache_content(get(name, envir = value, inherits = FALSE), seen)
    })
    return(list(names, content, cache_content(attributes(value), seen)))
  }
  if (is.function(value)) {
    if (is.primitive(value) || !is.null(cache_function_package(value))) {
      return(value)
    }
    return(list(deparse(value), cache_content(environment(value), seen)))
  }
  attrs <- attributes(value)
  if (is.list(value) || is.pairlist(value)) {
    value <- lapply(unclass(value), cache_content, seen = seen)
  } else if (is.null(attrs)) {
    return(value)
  }
  if (!is.null(attrs)) {
    attrs <- lapply(attrs, cache_content, seen = seen)
  }
  list(value, attrs)
}

# The package version; for a package installed from GitHub or similar,
# also the commit, since its version often stays the same between commits
cache_package_version <- function(package) {
  version <- as.character(utils::packageVersion(package))
  commit <- utils::packageDescription(package, fields = "RemoteSha")
  if (is.na(commit)) version else paste(version, commit)
}

# Names of the parts that differ between two fingerprints
cache_changed <- function(old, new) {
  names <- union(names(old), names(new))
  names[!mapply(identical, old[names], new[names])]
}

# Show the kept output, then the kept messages and warnings
cache_replay <- function(output, conditions) {
  if (length(output) > 0) {
    cat(output, sep = "\n")
  }
  for (condition in conditions) {
    if (inherits(condition, "warning")) {
      warning(conditionMessage(condition), call. = FALSE)
    } else {
      message(conditionMessage(condition), appendLF = FALSE)
    }
  }
}

cache_restore_seed <- function(seed) {
  if (!is.null(seed)) {
    assign(".Random.seed", seed, envir = globalenv()) # nolint: object_name_linter.
  }
}


# Errors unless x is one non-empty string.
check_string <- function(x, arg, call = rlang::caller_env()) {
  if (!rlang::is_string(x) || !nzchar(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a single non-empty string.",
      call = call
    )
  }
}
