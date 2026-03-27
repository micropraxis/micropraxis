# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

# assert_data_type -----------------------------------------------------------

test_that("assert_data_type passes when data_type is in allowed", {
  x <- mvd(counts = test_counts())
  expect_no_error(assert_data_type(x, allowed = "counts", call = "test"))
})

test_that("assert_data_type passes when data_type is one of several allowed", {
  x <- mvd(counts = test_counts())
  expect_no_error(
    assert_data_type(
      x,
      allowed = c("counts", "relative_abundance"),
      call = "test"
    )
  )
})

test_that("assert_data_type throws state_error when data_type not in allowed", {
  x <- mvd(counts = test_counts())

  expect_error(
    assert_data_type(x, allowed = "clr", call = "test_fn"),
    class = "state_error"
  )
})

test_that("assert_data_type state_error carries current and expected", {
  x <- mvd(counts = test_counts())

  err <- tryCatch(
    assert_data_type(x, allowed = c("clr", "relative_abundance"), call = "f"),
    state_error = function(e) e
  )

  expect_identical(err$current, "counts")
  expect_identical(err$expected, c("clr", "relative_abundance"))
})

# See how this is using internal_error...this is signaling that it should really
# never happen unless the user does something bad, like we are demonstrating
# here.
test_that("assert_data_type throws internal_error when data_type is NULL", {
  x <- mvd(counts = test_counts())
  x$state$data_type <- NULL

  expect_error(
    assert_data_type(x, allowed = "counts", call = "test"),
    class = "internal_error"
  )
})

# assert_zeros_absent --------------------------------------------------------

test_that("assert_zeros_absent passes when zeros_absent is TRUE", {
  counts <- matrix(
    c(1.0, 2.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- mvd(counts = counts)
  expect_no_error(assert_zeros_absent(x, call = "test"))
})

test_that("assert_zeros_absent throws state_error when zeros_absent is FALSE", {
  counts <- matrix(
    c(1.0, 0.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- mvd(counts = counts)

  expect_error(
    assert_zeros_absent(x, call = "clr"),
    class = "state_error"
  )
})

test_that("assert_zeros_absent throws internal_error when zeros_absent is NULL", {
  x <- mvd(counts = test_counts())
  x$state$zeros_absent <- NULL

  expect_error(
    assert_zeros_absent(x, call = "clr"),
    class = "internal_error"
  )
})

# assert_zeros_present -------------------------------------------------------

test_that("assert_zeros_present passes when zeros_absent is FALSE", {
  counts <- matrix(
    c(1.0, 0.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- mvd(counts = counts)
  expect_no_error(assert_zeros_present(x, call = "test"))
})

test_that("assert_zeros_present throws state_error when zeros_absent is TRUE", {
  counts <- matrix(
    c(1.0, 2.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- mvd(counts = counts)

  expect_error(
    assert_zeros_present(x, call = "replace_zeros_pseudocount"),
    class = "state_error"
  )
})

test_that("assert_zeros_present throws internal_error when zeros_absent is NULL", {
  x <- mvd(counts = test_counts())
  x$state$zeros_absent <- NULL

  expect_error(
    assert_zeros_present(x, call = "replace_zeros_pseudocount"),
    class = "internal_error"
  )
})
