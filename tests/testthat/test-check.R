test_that("check_string() takes one string that is not empty", {
  expect_no_error(check_string("a", "name"))
  for (wrong in list(NULL, NA_character_, "", 1, c("a", "b"))) {
    expect_error(check_string(wrong, "name"), "name.*single non-empty string")
  }
})

test_that("check_packages() takes NULL or installed packages", {
  expect_no_error(check_packages(NULL, "follow"))
  expect_no_error(check_packages(c("stats", "utils"), "follow"))
  expect_error(check_packages(1, "follow"), "follow.*package names")
  expect_error(check_packages(NA, "follow"), "follow.*package names")
  # only the one that is not there
  expect_error(
    check_packages(c("stats", "notapackage"), "follow"),
    "not installed: notapackage"
  )
})

test_that("check_seed() takes one whole number that set.seed() can use", {
  for (seed in list(NULL, 0, -1, 1L, .Machine$integer.max)) {
    expect_no_error(check_seed(seed, quote(1)))
  }
  for (seed in list(7.5, NA_real_, "1", c(1, 2), numeric(), 3e9, Inf)) {
    expect_error(check_seed(seed, quote(1)), "whole number")
  }
  expect_error(check_seed(1, quote(set.seed(2))), "not both")
  expect_no_error(check_seed(NULL, quote(set.seed(2))))
})

test_that("check_names() takes NULL or text", {
  expect_no_error(check_names(NULL, "keep"))
  expect_no_error(check_names(c("x", "the code"), "keep"))
  expect_error(check_names(TRUE, "keep"), "`keep` must be")
  expect_error(check_names(NA_character_, "keep"), "`keep` must be")
})
