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
