# File: tests/testthat/test-standard.R
context("Standard Numeric Calculations") # Requirement from your task

test_that("It adds positive integers correctly", {
  expect_equal(addFirstTwo(c(1, 2)), 3)
  expect_equal(addFirstTwo(c(10, 20, 30)), 30) # Should ignore the 3rd number
})

test_that("It adds negative numbers correctly", {
  expect_equal(addFirstTwo(c(-1, -1)), -2)
  expect_equal(addFirstTwo(c(-5, 2)), -3)
})

test_that("It handles decimals correctly", {
  expect_equal(addFirstTwo(c(1.5, 2.5)), 4.0)
  expect_equal(addFirstTwo(c(0.1, 0.2)), 0.3)
})
