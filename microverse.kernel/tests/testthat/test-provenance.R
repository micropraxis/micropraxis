# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

test_that("provenance accumultes", {
  x <- mvd(counts = test_counts(), metadata = test_metadata())

  x <- replace_zeros_pseudocount(x, value = 0.5)
  expect_length(x$provenance, 1)
  expect_provenance_step(
    x,
    step = "replace_zeros_pseudocount",
    args = list(value = 0.5)
  )

  x <- clr(x, base = 2)
  expect_length(x$provenance, 2)
  expect_provenance_step(x, step = "clr", args = list(base = 2))
})
