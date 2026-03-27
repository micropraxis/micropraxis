# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

# Output structure -----------------------------------------------------------

test_that("shannon returns an object with correct class hierarchy", {
  x <- mvd(counts = test_counts())
  result <- shannon(x, base = 2)

  expect_s3_class(result, "alpha")
  expect_s3_class(result, "microverse")
})

test_that("shannon sets method to 'shannon'", {
  x <- mvd(counts = test_counts())
  result <- shannon(x, base = 2)

  expect_identical(result$method, "shannon")
})

test_that("shannon stores the input mvd object faithfully", {
  x <- mvd(counts = test_counts())
  result <- shannon(x, base = 2)

  expect_identical(result$mvd, x)
})

test_that("shannon values are named with sample IDs", {
  x <- mvd(counts = test_counts())
  result <- shannon(x, base = 2)

  expect_identical(names(result$values), x$sample_ids)
})

# Provenance -----------------------------------------------------------------

test_that("shannon extends the source mvd provenance chain", {
  # One prior step is recorded in the mvd before calling shannon,
  # so the result's provenance must have length 2 and end with the
  # shannon step. This catches the bug where a fresh provenance is
  # created instead of extending the existing chain.

  result <- mvd(counts = test_counts()) |>
    replace_zeros_pseudocount(value = 0.5) |>
    shannon(base = 2)

  expect_length(result$provenance, 2)
  expect_provenance_step(result, step = "shannon", args = list(base = 2))
})

# Correctness ----------------------------------------------------------------

test_that("shannon computes entropy correctly (base 2)", {
  # sample_1: counts [2, 2, 0] -> proportions [0.5, 0.5] -> H = 1 bit
  # sample_2: counts [4, 2, 2] -> proportions [0.5, 0.25, 0.25] -> H = 1.5 bits
  counts <- matrix(
    c(
      # sample_1
      2.0,
      2.0,
      0.0,
      # sample_2
      4.0,
      2.0,
      2.0
    ),
    byrow = TRUE,
    nrow = 2,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )

  result <- mvd(counts = counts) |> shannon(base = 2)

  expect_equal(object = result$values[["sample_1"]], expected = 1)
  expect_equal(object = result$values[["sample_2"]], expected = 1.5)
})

test_that("shannon excludes zeros from entropy calculation", {
  # sample with one non-zero count has H = 0 regardless of zero counts
  counts <- matrix(
    c(4.0, 0.0, 0.0),
    nrow = 1,
    dimnames = list("sample_1", c("asv_1", "asv_2", "asv_3"))
  )

  result <- mvd(counts = counts) |> shannon(base = 2)

  expect_equal(object = result$values[["sample_1"]], expected = 0)
})

# TODO: need to decide what to really do about NA here
test_that("shannon propagates NA when a sample contains NA counts", {
  counts <- matrix(
    c(2.0, NA, 2.0),
    nrow = 1,
    dimnames = list("sample_1", c("asv_1", "asv_2", "asv_3"))
  )

  result <- mvd(counts = counts) |> shannon(base = 2)

  expect_true(is.na(result$values[["sample_1"]]))
})
