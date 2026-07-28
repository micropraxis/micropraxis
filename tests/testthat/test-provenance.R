# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("provenance class hierarchy", {
  it("has the correct s3 class hierarchy", {
    result <- new_provenance()

    expect_s3_class(result, "micropraxis_provenance")
    expect_s3_class(result, "micropraxis")
  })
})

test_that("provenance accumulates", {
  x <- micropraxis(counts = test_counts(), sample_data = test_sample_data())

  x <- replace_zeros_pseudocount(x, value = 0.5)
  expect_length(x$provenance, 2)
  expect_provenance_step(
    x,
    step = "replace_zeros_pseudocount",
    args = list(value = 0.5)
  )

  x <- clr(x, base = 2)
  expect_length(x$provenance, 3)
  expect_provenance_step(x, step = "clr", args = list(base = 2))
})

test_that("add step works", {
  test_that("add_step appends a step record to provenance", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    obj2 <- add_step(obj, step = "my_step", args = list(a = 1), call = NULL)
    expect_length(obj2$provenance, 2L)
    expect_identical(obj2$provenance[[2]]$step, "my_step")
    expect_identical(obj2$provenance[[2]]$args, list(a = 1))
  })

  test_that("add_step with no args defaults to an empty list", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    obj2 <- add_step(obj, step = "my_step", args = list(), call = NULL)
    expect_identical(obj2$provenance[[2]]$args, list())
  })

  test_that("add_step does not mutate the original object", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    provenance_before <- obj$provenance
    add_step(obj, step = "my_step", args = list(), call = NULL)

    expect_length(obj$provenance, 1L)
    expect_identical(obj$provenance, provenance_before)
  })
})

describe("append_step", {
  it("appends a list containing the step and args", {
    result <- append_step(
      new_provenance(),
      step = "my_step",
      args = list(a = 1),
      call = NULL
    )

    expect_length(object = result, n = 1L)
    expect_identical(object = result[[1]]$step, expected = "my_step")
    expect_identical(object = result[[1]]$args, expected = list(a = 1))
  })

  it("preserves the micropraxis_provenance class", {
    result <- append_step(
      new_provenance(),
      step = "my_step",
      args = list(),
      call = NULL
    )

    # regression test: append() strips class attributes because it calls c()
    # under the hood, silently downgrading the result to a bare list
    expect_s3_class(object = result, class = "micropraxis_provenance")
  })

  it("preserves the micropraxis class", {
    result <- append_step(
      new_provenance(),
      step = "my_step",
      args = list(),
      call = NULL
    )

    expect_s3_class(object = result, class = "micropraxis")
  })

  it("accumulates steps in call order", {
    result <- new_provenance() |>
      append_step(step = "first_step", args = list(), call = NULL) |>
      append_step(step = "second_step", args = list(), call = NULL)

    expect_length(object = result, n = 2L)
    expect_identical(object = result[[1]]$step, expected = "first_step")
    expect_identical(object = result[[2]]$step, expected = "second_step")
  })

  it("does not mutate the original provenance object", {
    original <- new_provenance()
    append_step(original, step = "my_step", args = list(), call = NULL)

    expect_length(object = original, n = 0L)
  })

  describe("when called on a non-provenance object", {
    it("errors via stop_dispatch", {
      expect_error(
        object = append_step(list(), step = "my_step", args = list())
      )
    })
  })
})
