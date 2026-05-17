# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# assert_data_type -----------------------------------------------------------

test_that("assert_data_type passes when data_type is in allowed", {
  x <- micropraxis(counts = test_counts())
  expect_no_error(assert_data_type(x, allowed = "counts", call = "test"))
})

test_that("assert_data_type passes when data_type is one of several allowed", {
  x <- micropraxis(counts = test_counts())
  expect_no_error(
    assert_data_type(
      x,
      allowed = c("counts", "relative_abundance"),
      call = "test"
    )
  )
})

test_that("assert_data_type throws state_error when data_type not in allowed", {
  x <- micropraxis(counts = test_counts())

  expect_error(
    assert_data_type(x, allowed = "clr", call = "test_fn"),
    class = "micropraxis_state_error"
  )
})

test_that("assert_data_type state_error carries current and expected", {
  x <- micropraxis(counts = test_counts())

  err <- tryCatch(
    assert_data_type(x, allowed = c("clr", "relative_abundance"), call = "f"),
    micropraxis_state_error = function(e) e
  )

  expect_identical(err$current, "counts")
  expect_identical(err$expected, c("clr", "relative_abundance"))
})

# See how this is using internal_error...this is signaling that it should really
# never happen unless the user does something bad, like we are demonstrating
# here.
test_that("assert_data_type throws internal_error when data_type is NULL", {
  x <- micropraxis(counts = test_counts())
  x$state$data_type <- NULL

  expect_error(
    assert_data_type(x, allowed = "counts", call = "test"),
    class = "micropraxis_internal_error"
  )
})

# assert_zeros_absent --------------------------------------------------------

test_that("assert_zeros_absent passes when no zeros are present", {
  counts <- matrix(
    c(1.0, 2.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- micropraxis(counts = counts)
  expect_no_error(assert_zeros_absent(x, call = "test"))
})

test_that("assert_zeros_absent throws state_error when zeros are present", {
  counts <- matrix(
    c(1.0, 0.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- micropraxis(counts = counts)

  expect_error(
    assert_zeros_absent(x, call = "clr"),
    class = "micropraxis_state_error"
  )
})

# assert_zeros_present -------------------------------------------------------

test_that("assert_zeros_present passes when zeros are present", {
  counts <- matrix(
    c(1.0, 0.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- micropraxis(counts = counts)
  expect_no_error(assert_zeros_present(x, call = "test"))
})

test_that("assert_zeros_present throws state_error when zeros are absent", {
  counts <- matrix(
    c(1.0, 2.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- micropraxis(counts = counts)

  expect_error(
    assert_zeros_present(x, call = "replace_zeros_pseudocount"),
    class = "micropraxis_state_error"
  )
})
