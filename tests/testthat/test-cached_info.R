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
  expect_equal(info$duration, "0.2 secs")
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

test_that("the errors of cached_info() say what is wrong", {
  withr::local_options(cached.dir = NULL)
  expect_snapshot(error = TRUE, {
    cached_info("missing")
    cached_info(1)
    cached_info("a", dir = "")
  })
})
