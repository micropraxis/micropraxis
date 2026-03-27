# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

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

  expect_provenance_step(
    x,
    step = "clr",
    args = list(base = 2)
  )
})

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

test_that("clr preserves NA values", {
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
