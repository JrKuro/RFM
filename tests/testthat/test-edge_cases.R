# File: tests/testthat/test-edge_cases.R
context("Edge Cases and Errors")

test_that("It returns NA if vector is too short", {
  # If vector has only 1 element, vec[2] is NA, so result is NA
  expect_equal(addFirstTwo(c(5)), NA_real_)

  # If vector is empty, vec[1] is NA, so result is NA
  expect_equal(addFirstTwo(numeric(0)), NA_real_)
})

test_that("It throws an error for character vectors", {
  # This expects the code to CRASH (which is what we want for invalid input)
  expect_error(addFirstTwo(c("a", "b")))
})

test_that("It throws an error for mixed types (coerced to char)", {
  # c(1, "z") becomes c("1", "z"), which causes a math error
  expect_error(addFirstTwo(c(1, "z")))
})
