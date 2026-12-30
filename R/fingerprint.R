# The key of a step: one hash per part that its code depends on

# One hash per part the code depends on, named after that part. The names of
# variables and functions come from the user, so they can meet the names that
# parts have here: see cache_label() and cache_unique_parts().
cache_fingerprint <- function(
  code,
  env,
  skip = NULL,
  follow = NULL,
  extra = NULL,
  seed = NULL
) {
  follow <- cache_sort(unique(follow)) # their order does not matter
  settings <- list(RNGkind(), getOption("mc.cores"), cache_r_version())
  parts <- list(
    "the code" = rlang::hash(deparse(code)),
    settings = rlang::hash(settings)
  )
  # without a seed, the random numbers of the code depend on the random number
  # state before it
  if (!is.null(seed)) {
    parts[["the seed"]] <- rlang::hash(as.integer(seed))
  } else if (!"set.seed" %in% all.names(code)) {
    state <- get0(".Random.seed", envir = globalenv())
    parts[["random number state"]] <- rlang::hash(state)
  }
  wrapper <- function() NULL # the code as a function, for codetools
  uses_dots <- any(grepl("^[.]{2}([.]|[0-9]+$)", all.names(code)))
  if (uses_dots) {
    formals(wrapper) <- alist(... = ) # or codetools warns
  }
  body(wrapper) <- code
  environment(wrapper) <- env
  seen <- new.env() # names already handled, so each is hashed once
  for (name in skip) {
    assign(name, TRUE, envir = seen)
  }
  parts <- c(parts, cache_dependencies(wrapper, seen, follow = follow))
  if (uses_dots) {
    dots <- cache_name_parts("...", env, seen, "the code", follow)
    parts <- c(parts, dots)
  }
  parts <- cache_unique_parts(parts)
  parts$extra <- cache_hash(extra, seen)
  parts
}

# The name of the part for a variable or function: its own name, unless a part
# of the key that is always there has that name
cache_label <- function(name, value) {
  own <- c("the code", "settings", "random number state", "the seed", "extra")
  if (!name %in% own) {
    return(name)
  }
  paste0(name, if (is.function(value)) " (function)" else " (variable)")
}

# Parts are compared by name. Parts with the same name that are all the same
# count once; if they differ, each gets a number, so none is left out.
cache_unique_parts <- function(parts) {
  first <- parts[match(names(parts), names(parts))]
  differs <- names(parts)[!mapply(identical, parts, first)]
  parts <- parts[!duplicated(names(parts)) | names(parts) %in% differs]
  number <- stats::ave(seq_along(parts), names(parts), FUN = seq_along)
  again <- number > 1
  names(parts)[again] <- paste(names(parts), number)[again]
  parts
}

# R as major.minor: a patch update does not change results
cache_r_version <- function(version = R.version) {
  paste(version$major, sub("[.].*", "", version$minor), sep = ".")
}

# The packages that come with R. Their version is the full version of R.
cache_r_packages <- c(
  "base",
  "compiler",
  "datasets",
  "graphics",
  "grDevices",
  "grid",
  "methods",
  "parallel",
  "splines",
  "stats",
  "stats4",
  "tcltk",
  "tools",
  "utils"
)

# A fingerprint in which the packages of R have a version as major.minor. The
# full version is what is saved, so it can still be looked up.
cache_without_patch <- function(fingerprint) {
  parts <- intersect(names(fingerprint), paste("package", cache_r_packages))
  fingerprint[parts] <- lapply(fingerprint[parts], function(version) {
    sub("^([0-9]+[.][0-9]+)[.].*", "\\1", version)
  })
  fingerprint
}

# Names of the parts that differ between two fingerprints
cache_changed <- function(old, new) {
  old <- cache_without_patch(old)
  new <- cache_without_patch(new)
  names <- union(names(old), names(new))
  names[!mapply(identical, old[names], new[names])]
}

# The parts for everything a function uses, followed into the functions it
# calls. `seen` is shared by the whole walk: the names handled so far, each with
# the environments it was found in, or TRUE for a name to skip. Only this
# function, cache_name_parts() and cache_package_part() change it.
cache_dependencies <- function(fn, seen, owner = "the code", follow = NULL) {
  parts <- list()
  for (package in cache_used_packages(cache_code(fn))) {
    parts <- c(parts, cache_package_part(package, seen))
  }
  for (search in cache_find_names(fn, follow)) {
    for (name in search$names) {
      found <- cache_name_parts(name, search$env, seen, owner, follow)
      parts <- c(parts, found)
    }
  }
  parts
}

# The names a function uses, and the environment to look them up from: a list
# with `names` and `env` for each place to search. Besides the names in the code
# these are strings that name a function (as in do.call("f")) and S3 methods of
# the functions called, also of those called with ::. Names in the packages to
# follow are looked up from inside the package, so internal functions and
# methods count too.
cache_find_names <- function(fn, follow = NULL) {
  env <- environment(fn)
  code <- cache_code(fn)
  globals <- cache_sort(codetools::findGlobals(fn))
  names <- c(globals, cache_function_strings(code, env))
  if (cache_is_followed(env, follow)) {
    names <- setdiff(names, cache_changed_names(body(fn)))
  }
  qualified <- cache_qualified_names(code)
  methods <- c(
    cache_s3_methods(names, env),
    # only functions: most generics called with :: have no method here, and
    # a variable named like one should not count
    cache_s3_methods(qualified, env, mode = "function")
  )
  searches <- list(list(names = unique(c(names, methods)), env = env))
  if (length(follow) == 0) {
    return(searches)
  }

  called <- c(names, qualified)
  # package code can also call methods defined in the global environment
  global <- list(
    names = cache_s3_methods(called, globalenv(), mode = "function"),
    env = globalenv()
  )
  inside <- lapply(follow, function(package) {
    namespace <- asNamespace(package)
    list(
      names = c(
        cache_qualified_names(code, package),
        cache_s3_methods(called, namespace, mode = "function")
      ),
      env = namespace
    )
  })
  c(searches, list(global), inside)
}

# The parts for one name looked up from env, with the parts of what it uses if
# it is a function. Functions from packages count by their package version, S4
# generics also by their methods. A name counts once per environment it is
# found in: two closures with the same code each count by their own variables,
# the second as "name (function)". A name that is not found (e.g. a column name
# in subset()) has no parts.
cache_name_parts <- function(name, env, seen, owner, follow) {
  homes <- seen[[name]]
  if (isTRUE(homes)) {
    return(list())
  }
  object <- cache_find_object(name, env, follow)
  if (is.null(object)) {
    return(list())
  }
  value <- object$value
  parts <- list()
  if (object$followed) {
    parts <- cache_package_part(object$package, seen)
  }
  done <- any(vapply(homes, identical, NA, object$home))
  if (done || (object$in_followed && cache_is_state(value))) {
    return(parts)
  }
  assign(name, c(homes, list(object$home)), envir = seen)

  label <- if (object$inside) {
    paste0(getNamespaceName(object$home), "::", name)
  } else if (length(homes) > 0) {
    paste0(name, " (", owner, ")")
  } else {
    cache_label(name, value)
  }
  methods <- NULL
  if (methods::is(value, "genericFunction")) {
    methods <- cache_s4_methods(value, follow)
  }
  for (method in methods) {
    parts <- c(parts, cache_dependencies(method, seen, label, follow))
  }
  if (!is.null(object$package) && !object$followed) {
    parts <- c(parts, cache_package_part(object$package, seen))
    if (length(methods) > 0) {
      parts[[label]] <- cache_function_hash(methods)
    }
  } else if (is.function(value)) {
    parts[[label]] <- cache_function_hash(c(list(value), methods))
    parts <- c(parts, cache_dependencies(value, seen, label, follow))
  } else {
    parts[[label]] <- cache_hash(value, seen)
  }
  parts
}

# What a name stands for, seen from env; NULL if it is not found. Gives its
# `value`, its `home` (the environment it is in), the `package` it comes from
# (NULL if none), whether that package is `followed`, whether its home is
# `inside` a followed package, and whether it is in one or in a function there.
cache_find_object <- function(name, env, follow) {
  home <- cache_find_home(name, env)
  if (is.null(home)) {
    return(NULL)
  }
  value <- cache_get(name, home)
  package <- cache_function_package(value)
  if (is.null(package) && isNamespace(env) && !identical(home, env)) {
    package <- cache_import_package(name, env)
  }
  followed <- !is.null(package) && package %in% follow
  if (followed) {
    home <- asNamespace(package)
  }
  list(
    value = value,
    home = home,
    package = package,
    followed = followed,
    inside = isNamespace(home) && getNamespaceName(home) %in% follow,
    in_followed = cache_is_followed(home, follow)
  )
}

# The value of a name in env. The frame of a function can also hold an argument
# that was not given, and `...`: these give a text and a list.
cache_get <- function(name, env) {
  # an object of a reference class is an environment too, but not for mget()
  found <- mget(name, envir = as.environment(env))
  if (rlang::is_missing(found[[1]])) {
    return("argument not given")
  }
  if (typeof(found[[1]]) == "...") {
    return(eval(quote(list(...)), env))
  }
  found[[1]]
}

# Is env a package to follow, or the environment of a function made in one?
cache_is_followed <- function(env, follow) {
  top <- topenv(env)
  isNamespace(top) && getNamespaceName(top) %in% follow
}

# The variables that code changes outside itself, with <<-. In a package these
# are counters and the like: they change while the code stays the same.
cache_changed_names <- function(code) {
  if (!is.call(code)) {
    return(character())
  }
  found <- character()
  if (identical(code[[1]], as.name("<<-"))) {
    target <- code[[2]]
    while (is.call(target)) {
      target <- target[[2]] # x in names(x)[1] <<- "a"
    }
    found <- as.character(target)
  }
  c(found, unlist(lapply(as.list(code), cache_changed_names)))
}

# Is this no code of a package: a plain environment, where packages keep their
# state, or a pointer to compiled code, which differs in every session?
cache_is_state <- function(value) {
  plain <- is.environment(value) && !is.object(value)
  plain || inherits(value, "NativeSymbolInfo")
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

# The package version; for a package installed from GitHub or similar,
# also the commit, since its version often stays the same between commits
cache_package_version <- function(package) {
  version <- as.character(utils::packageVersion(package))
  commit <- utils::packageDescription(package, fields = "RemoteSha")
  if (is.na(commit)) version else paste(version, commit)
}

# The environment a name is bound in, seen from env; NULL if none. From a
# namespace, look only in the package, its imports and base: a name found
# in the global environment or an attached package is there by accident.
cache_find_home <- function(name, env) {
  last <- if (isNamespace(env)) globalenv() else emptyenv()
  while (!identical(env, last)) {
    if (exists(name, envir = env, inherits = FALSE)) {
      return(env)
    }
    env <- parent.env(env)
  }
  NULL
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

# In the same order on every computer: sort() and ls() follow the language
cache_sort <- function(x) {
  if (length(x) == 0) x else sort(x, method = "radix")
}

# The names in an environment
cache_ls <- function(env) {
  cache_sort(ls(env, all.names = TRUE, sorted = FALSE))
}

# The code of a function as one string
cache_code <- function(fn) {
  paste(deparse(fn), collapse = "\n")
}

# Packages named with :: or ::: in code, if they are installed
cache_used_packages <- function(code) {
  pattern <- "[[:alnum:].]+(?=:::?)"
  found <- regmatches(code, gregexpr(pattern, code, perl = TRUE))[[1]]
  found <- unique(found)
  installed <- vapply(found, function(p) nzchar(system.file(package = p)), NA)
  found[installed]
}

# Names called with :: or ::: in code, of any package or one
cache_qualified_names <- function(code, package = NULL) {
  pattern <- "[[:alnum:].]+:::?(`[^`]+`|[[:alnum:]._]+)"
  found <- unique(regmatches(code, gregexpr(pattern, code, perl = TRUE))[[1]])
  if (!is.null(package)) {
    found <- found[sub(":.*", "", found) == package]
  }
  unique(gsub("`", "", sub("^[^:]+:+", "", found), fixed = TRUE))
}

# Strings in code that name a function, as in do.call("f")
cache_function_strings <- function(code, env) {
  pattern <- "\"[[:alpha:].][[:alnum:]._]*\""
  found <- regmatches(code, gregexpr(pattern, code))[[1]]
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
  candidates <- if (isNamespace(env)) cache_ls(env)
  while (!identical(env, emptyenv())) {
    if (nzchar(environmentName(env)) && !identical(env, globalenv())) {
      break
    }
    candidates <- c(candidates, cache_ls(env))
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
  signatures <- cache_ls(table)
  found <- mget(signatures, envir = table)
  packages <- lapply(found, cache_function_package)
  found[vapply(packages, function(p) is.null(p) || p %in% follow, NA)]
}
