# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

test_that("provenance accumultes", {
  x <- micropraxis(counts = test_counts(), sample_data = test_sample_data())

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
