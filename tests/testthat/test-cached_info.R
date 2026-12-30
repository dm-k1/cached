test_that("cached_info() says when and with what a value was computed", {
  dir <- local_cache()
  x <- 1:3
  before <- Sys.time()
  suppressMessages(cached("info", {
    Sys.sleep(0.2)
    sum(x)
  }))
  after <- Sys.time()

  info <- cached_info("info")
  expect_equal(info$name, "info")
  expect_equal(info$file, file.path(dir, "info.rds"))
  # a busy computer takes longer than the step sleeps
  expect_match(info$duration, "^[0-9.]+ secs$")
  seconds <- as.numeric(sub(" secs", "", info$duration))
  expect_gte(seconds, 0.2)
  expect_lte(seconds, round(as.numeric(after - before, units = "secs"), 1))
  expect_true("x" %in% info$parts)
  expect_equal(info$session$R.version$version.string, R.version$version.string)
  # when it started, not when it was done
  expect_true(info$computed >= before)
  expect_true(info$computed <= after - 0.2)
})

test_that("cached_info() reads files from before the session was kept", {
  dir <- local_cache()
  file <- file.path(dir, "old.rds")
  suppressMessages(cached("old", 1))
  saved <- readRDS(file)
  saved$session <- NULL
  saveRDS(saved, file)
  expect_null(cached_info("old")$session)
  expect_message(cached("old", 1), "loaded")
})

test_that("cached_info() gives the versions of the packages the code uses", {
  dir <- local_cache()
  file <- file.path(dir, "used.rds")
  x <- 1:3
  suppressMessages(cached("used", if (FALSE) cli::rule() else sum(x)))
  versions <- cached_info("used")$versions
  expect_setequal(names(versions), c("cli", "base"))
  expect_match(versions[["cli"]], as.character(utils::packageVersion("cli")))

  # as it was saved, not as it is now
  saved <- readRDS(file)
  saved$fingerprint[["package cli"]] <- "1.0 abc"
  saveRDS(saved, file)
  expect_equal(cached_info("used")$versions[["cli"]], "1.0 abc")

  saved$fingerprint <- saved$fingerprint["the code"]
  saveRDS(saved, file)
  expect_length(cached_info("used")$versions, 0)
})

test_that("cached_info() says what was kept, and what it was computed with", {
  dir <- local_cache()
  file <- file.path(dir, "k.rds")
  x <- 1
  run <- function(...) suppressMessages(cached("k", cli::ansi_strip(x), ...))
  run()
  none <- cached_info("k")$kept
  expect_equal(dim(none), c(0, 2))

  # as if it was computed with an older cli
  saved <- readRDS(file)
  saved$fingerprint[["package cli"]] <- "1.0"
  saveRDS(saved, file)
  run(keep = "package cli")
  x <- 2
  run(keep = "x")
  info <- cached_info("k")
  expect_equal(info$versions[["cli"]], "1.0")
  expect_equal(info$kept$part, c("package cli", "x"))
  expect_s3_class(info$kept$time, "POSIXct")
  expect_equal(lapply(none, class), lapply(info$kept, class))
  expect_equal(info$computed, saved$time)
})

test_that("the errors of cached_info() say what is wrong", {
  withr::local_options(cached.dir = NULL)
  expect_snapshot(error = TRUE, {
    cached_info("missing")
    cached_info(1)
    cached_info("a", dir = "")
  })
})
