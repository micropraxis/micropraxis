# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

# State guards ---------------------------------------------------------------

test_that("clr throws state_error when zeros exist and have not been replaced", {
  x <- mvd(
    counts = matrix(
      c(10.0, 0.0, 5.0, 3.0, 8.0, 1.0),
      nrow = 2,
      dimnames = list(
        c("sample_1", "sample_2"),
        c("asv_1", "asv_2", "asv_3")
      )
    )
  )

  expect_error(clr(x, base = 2), class = "state_error")
})

test_that("clr does not throw when data has no zeros and replace_zeros has not been called", {
  x <- mvd(
    counts = matrix(
      c(10.0, 1.0, 5.0, 3.0, 8.0, 1.0),
      nrow = 2,
      dimnames = list(
        c("sample_1", "sample_2"),
        c("asv_1", "asv_2", "asv_3")
      )
    )
  )

  expect_no_error(clr(x, base = 2))
})

test_that("clr throws state_error when data is already CLR-transformed", {
  x <- test_mvd_clr()

  expect_error(clr(x, base = 2), class = "state_error")
})

# State mutations ------------------------------------------------------------

test_that("clr sets data_type to 'clr'", {
  x <- test_mvd_clr()

  expect_identical(x$state$data_type, "clr")
})

test_that("clr does not change zeros_absent", {
  counts <- matrix(
    c(1.0, 2.0, 4.0, 4.0, 2.0, 1.0),
    nrow = 2,
    byrow = TRUE,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )
  x <- mvd(counts = counts)
  zeros_absent_before <- x$state$zeros_absent
  x <- clr(x, base = 2)

  expect_identical(x$state$zeros_absent, zeros_absent_before)
})

# Provenance -----------------------------------------------------------------

test_that("clr records provenance step with args", {
  counts <- matrix(
    c(1.0, 2.0, 4.0, 4.0, 2.0, 1.0),
    nrow = 2,
    byrow = TRUE,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )

  x <- mvd(counts = counts) |>
    clr(base = 2)

  expect_provenance_step(x, step = "clr", args = list(base = 2))
})

# Correctness ----------------------------------------------------------------

test_that("clr applies the CLR formula row-wise (sample-wise)", {
  counts <- matrix(
    c(1.0, 2.0, 4.0, 4.0, 2.0, 1.0),
    nrow = 2,
    byrow = TRUE,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )

  x <- mvd(counts = counts) |>
    clr(base = 2)

  # log2(c(1, 2, 4)) = c(0, 1, 2); mean = 1; clr = c(-1, 0, 1)
  expect_equal(
    object = x$counts["sample_1", ],
    expected = c(asv_1 = -1, asv_2 = 0, asv_3 = 1)
  )

  # log2(c(4, 2, 1)) = c(2, 1, 0); mean = 1; clr = c(1, 0, -1)
  expect_equal(
    object = x$counts["sample_2", ],
    expected = c(asv_1 = 1, asv_2 = 0, asv_3 = -1)
  )
})

# NA handling ----------------------------------------------------------------

test_that("clr propagates NA across the full sample row", {
  # When any count is NA, log() produces NA for that element, which
  # propagates through mean(), making the entire CLR row NA.
  counts <- matrix(
    c(1.0, 2.0, 4.0, 4.0, NA, 1.0),
    nrow = 2,
    byrow = TRUE,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )

  x <- mvd(counts = counts) |>
    clr(base = 2)

  expect_true(is.na(x$counts["sample_2", "asv_2"]))
})
