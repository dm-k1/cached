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
  extra = NULL
) {
  cache_fingerprint(code, env, skip, follow, extra)
}
