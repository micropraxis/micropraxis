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

test_that("add step works", {
  test_that("add_step appends a step record to provenance", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    obj2 <- add_step(obj, step = "my_step", args = list(a = 1))
    expect_length(obj2$provenance, 1L)
    expect_identical(obj2$provenance[[1]]$step, "my_step")
    expect_identical(obj2$provenance[[1]]$args, list(a = 1))
  })

  test_that("add_step with no args defaults to an empty list", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    obj2 <- add_step(obj, step = "my_step")
    expect_identical(obj2$provenance[[1]]$args, list())
  })

  test_that("add_step does not mutate the original object", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    add_step(obj, step = "my_step")
    expect_length(obj$provenance, 0L)
  })
})
