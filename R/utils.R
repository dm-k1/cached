# Helpers for cached(): the key, hashing and replay.

# One hash per part the code depends on, named after that part
cache_fingerprint <- function(code, env, skip, follow = NULL) {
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
  parts <- c(parts, cache_dependencies(wrapper, seen, follow = follow))
  parts[!duplicated(names(parts))]
}

# Variables and functions used by a function, followed into the functions
# it calls. Besides the names in the code, this takes strings that name a
# function (as in do.call("f")) and S3 methods of the functions called,
# also of those called with ::. Names in the packages to follow are looked
# up from inside the package, so internal functions and methods count too.
cache_dependencies <- function(
  fn,
  seen,
  owner = "the code",
  follow = NULL
) {
  env <- environment(fn)
  parts <- list()
  for (package in cache_used_packages(fn)) {
    parts <- c(parts, cache_package_part(package, seen))
  }
  names <- c(codetools::findGlobals(fn), cache_function_strings(fn, env))
  qualified <- cache_qualified_names(fn)
  methods <- c(
    cache_s3_methods(names, env),
    # only functions: most generics called with :: have no method here, and
    # a variable named like one should not count
    cache_s3_methods(qualified, env, mode = "function")
  )
  called <- c(names, qualified)
  names <- unique(c(names, methods))
  parts <- c(parts, cache_name_parts(names, env, seen, owner, follow))
  if (length(follow) > 0) {
    # package code can also call methods defined in the global environment
    methods <- cache_s3_methods(called, globalenv(), mode = "function")
    parts <- c(
      parts,
      cache_name_parts(methods, globalenv(), seen, owner, follow)
    )
  }
  for (package in follow) {
    namespace <- asNamespace(package)
    names <- c(
      cache_qualified_names(fn, package),
      cache_s3_methods(called, namespace, mode = "function")
    )
    parts <- c(parts, cache_name_parts(names, namespace, seen, owner, follow))
  }
  parts
}

# The parts for names looked up from env, with the parts of the functions
# among them. Functions from packages count by their package version, S4
# generics also by their methods. A name counts once per environment it is
# found in: two closures with the same code each count by their own
# variables, the second as "name (function)". Names not found (e.g. column
# names in subset()) are left out. Objects of a package to follow are named
# "package::name".
cache_name_parts <- function(names, env, seen, owner, follow) {
  parts <- list()
  for (name in names) {
    home <- cache_binding_env(name, env)
    entry <- get0(name, envir = seen, inherits = FALSE)
    if (is.null(home) || isTRUE(entry)) {
      next
    }
    value <- get(name, envir = home, inherits = FALSE)
    package <- cache_function_package(value)
    if (is.null(package) && isNamespace(env) && !identical(home, env)) {
      package <- cache_import_package(name, env)
    }
    followed <- !is.null(package) && package %in% follow
    if (followed) {
      parts <- c(parts, cache_package_part(package, seen))
      home <- asNamespace(package)
      package <- NULL
    }
    if (any(vapply(entry, identical, NA, home))) {
      next
    }
    label <- if (length(entry) == 0) name else paste0(name, " (", owner, ")")
    if (isNamespace(home) && getNamespaceName(home) %in% follow) {
      # not code: plain environments, where packages keep their state, and
      # pointers to compiled code, which differ in every session
      state <- is.environment(value) && !is.object(value)
      if (state || inherits(value, "NativeSymbolInfo")) {
        next
      }
      label <- paste0(getNamespaceName(home), "::", name)
    }
    assign(name, c(as.list(entry), list(home)), envir = seen)
    methods <- NULL
    if (methods::is(value, "genericFunction")) {
      methods <- cache_s4_methods(value, follow)
      for (method in methods) {
        parts <- c(parts, cache_dependencies(method, seen, label, follow))
      }
    }
    if (!is.null(package)) {
      parts <- c(parts, cache_package_part(package, seen))
      if (length(methods) > 0) {
        parts[[label]] <- cache_function_hash(methods)
      }
    } else if (is.function(value)) {
      parts[[label]] <- cache_function_hash(c(list(value), methods))
      parts <- c(parts, cache_dependencies(value, seen, label, follow))
    } else {
      parts[[label]] <- cache_hash(value)
    }
  }
  parts
}

# The environment a name is bound in, seen from env; NULL if none. From a
# namespace, look only in the package, its imports and base: a name found
# in the global environment or an attached package is there by accident.
cache_binding_env <- function(name, env) {
  last <- if (isNamespace(env)) globalenv() else emptyenv()
  while (!identical(env, last)) {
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
# are not found. For a namespace, the functions in that package.
cache_s3_methods <- function(names, env, mode = "any") {
  from <- env
  candidates <- if (isNamespace(env)) ls(env, all.names = TRUE)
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
  found[vapply(found, exists, NA, envir = from, mode = mode)]
}

# Methods of an S4 generic that are not defined in a package, or in one to
# follow, sorted by their signature
cache_s4_methods <- function(generic, follow) {
  table <- methods::getMethodsForDispatch(generic)
  signatures <- sort(ls(table, all.names = TRUE))
  found <- mget(signatures, envir = table)
  packages <- lapply(found, cache_function_package)
  found[vapply(packages, function(p) is.null(p) || p %in% follow, NA)]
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

# Names called with :: or ::: in a function's code, of any package or one
cache_qualified_names <- function(fn, package = NULL) {
  text <- paste(deparse(fn), collapse = "\n")
  pattern <- "[[:alnum:].]+:::?(`[^`]+`|[[:alnum:]._]+)"
  found <- unique(regmatches(text, gregexpr(pattern, text, perl = TRUE))[[1]])
  if (!is.null(package)) {
    found <- found[sub(":.*", "", found) == package]
  }
  unique(gsub("`", "", sub("^[^:]+:+", "", found), fixed = TRUE))
}

# The package a namespace imports a name from, base if none
cache_import_package <- function(name, namespace) {
  for (package in unique(names(getNamespaceImports(namespace)))) {
    if (package != "base" && name %in% getNamespaceExports(package)) {
      return(package)
    }
  }
  "base"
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
    return(list(names, content, cache_content(cache_attributes(value), seen)))
  }
  if (is.function(value)) {
    package <- cache_function_package(value)
    if (!is.null(package)) {
      return(list(deparse(value), paste("package", package)))
    }
    return(list(deparse(value), cache_content(environment(value), seen)))
  }
  if (typeof(value) == "externalptr") {
    # What a pointer points to cannot be read, so it counts as changed in every
    # new session. Only a null pointer is always the same.
    null <- identical(value, methods::new("externalptr"))
    return(if (null) "null pointer" else value)
  }
  attrs <- cache_attributes(value)
  if (is.list(value) || is.pairlist(value)) {
    value <- lapply(unclass(value), cache_content, seen = seen)
  } else if (cache_has_address(value)) {
    # rlang::hash() would follow the address, so take the value apart
    attributes(value) <- NULL
    if (is.call(value) || is.expression(value)) {
      value <- lapply(as.list(value), cache_content, seen = seen)
    }
  } else if (is.null(attrs)) {
    return(value)
  }
  if (!is.null(attrs)) {
    attrs <- lapply(attrs, cache_content, seen = seen)
  }
  list(value, attrs)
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

# Error for on_change = "stop". changed is NULL if the file is unreadable.
cache_stop <- function(name, file, changed = NULL, call = rlang::caller_env()) {
  problem <- "{name}: not run again, changed: {changed}."
  if (is.null(changed)) {
    problem <- "{name}: not run, the saved file cannot be read."
  }
  cli::cli_abort(
    c(
      problem,
      i = "To run it and replace the saved value, use {.code rerun = TRUE} or delete {.file {file}}."
    ),
    class = "cached_stop",
    name = name,
    file = file,
    changed = changed,
    call = call
  )
}

# Create the cache folder, with a .gitignore that ignores everything in it.
# A folder that exists already can hold other files, so it is left as it is.
cache_create_dir <- function(dir) {
  created <- dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (created) {
    writeLines(
      c("# Made by cached: cache files can hold raw data and file paths", "*"),
      file.path(dir, ".gitignore")
    )
  }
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

# Errors unless x is NULL or names of installed packages.
check_packages <- function(x, arg, call = rlang::caller_env()) {
  if (!is.null(x) && !rlang::is_character(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be {.code NULL} or package names.",
      call = call
    )
  }
  missing <- x[!vapply(x, requireNamespace, NA, quietly = TRUE)]
  if (length(missing) > 0) {
    cli::cli_abort(
      "{.arg {arg}} names packages that are not installed: {.pkg {missing}}.",
      call = call
    )
  }
}
