test_that("cached_changed() says what cached() would do, without doing it", {
  dir <- local_cache()
  withr::local_seed(1)
  x <- 1
  ran <- 0
  compare <- function() {
    cached_changed(
      "c",
      {
        ran <<- ran + 1
        x
      },
      skip = "ran"
    )
  }
  expect_equal(compare(), "no saved file")
  suppressMessages(cached(
    "c",
    {
      ran <<- ran + 1
      x
    },
    skip = "ran"
  ))
  file <- file.path(dir, "c.rds")
  before <- list(tools::md5sum(file), .Random.seed)
  expect_equal(compare(), character())
  x <- 2
  expect_equal(compare(), "x")
  writeLines("not an rds file", file)
  expect_equal(compare(), "the saved file cannot be read")
  expect_equal(ran, 1)
  expect_identical(.Random.seed, before[[2]])
  expect_equal(list.files(dir), "c.rds")
})

test_that("cached_changed() creates no folder", {
  dir <- file.path(withr::local_tempdir(), "new")
  expect_equal(cached_changed("a", 1, dir = dir), "no saved file")
  expect_false(dir.exists(dir))
})

test_that("cached_changed() has the arguments of cached() that count", {
  local_cache()
  suppressMessages(cached("a", stats::rnorm(1), extra = 1, seed = 1))
  same <- cached_changed("a", stats::rnorm(1), extra = 1, seed = 1)
  expect_equal(same, character())
  changed <- cached_changed("a", stats::rnorm(1), extra = 2, seed = 2)
  expect_setequal(changed, c("extra", "the seed"))
  suppressMessages(cached("f", cli::symbol, follow = "cli"))
  expect_true("cli::symbol" %in% cached_changed("f", cli::symbol))
  same <- cached_changed("f", cli::symbol, follow = "cli")
  expect_equal(same, character())
  # a change that was kept is no change here either
  x <- 1
  suppressMessages(cached("k", x))
  x <- 2
  suppressMessages(cached("k", x, keep = "x"))
  expect_equal(cached_changed("k", x), character())
  x <- 1
  expect_equal(cached_changed("k", x), character())
})

test_that("the errors of cached_changed() name that function", {
  expect_snapshot(error = TRUE, {
    cached_changed("", 1)
    cached_changed("a", set.seed(1), seed = 1)
  })
})
