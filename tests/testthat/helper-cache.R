# A cache folder for one test. cached() and cached_info() use it by themselves.
local_cache <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_options(cached.dir = dir, .local_envir = env)
  dir
}

# The key of code that is given as quote(...)
fake_key <- function(
  code,
  env = parent.frame(),
  skip = NULL,
  follow = NULL,
  extra = NULL,
  seed = NULL
) {
  cache_fingerprint(code, env, skip, follow, extra, seed)
}

# Set variables in the global environment for one test. Code made with
# script(...) is there too, as in a script of a user.
local_global <- function(..., env = parent.frame()) {
  values <- list(...)
  list2env(values, globalenv())
  withr::defer(
    rm(list = intersect(names(values), ls(globalenv())), envir = globalenv()),
    envir = env
  )
}
script <- function(code) eval(substitute(code), globalenv())
