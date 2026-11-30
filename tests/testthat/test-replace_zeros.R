# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("replacing zeros with pseudocount", {
  # State guards ---------------------------------------------------------------

  test_that("replace_zeros_constant throws state_error when data has no zeros", {
    counts <- matrix(
      c(1.0, 2.0, 3.0, 4.0, 5.0, 6.0),
      nrow = 2,
      dimnames = list(
        c("sample_1", "sample_2"),
        c("asv_1", "asv_2", "asv_3")
      )
    )
    x <- micropraxis(counts = counts)

    expect_error(
      replace_zeros_constant(x, zero_replacement_value = 0.5),
      class = "micropraxis_state_error"
    )
  })

  test_that("replace_zeros_constant throws state_error when called twice", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_constant(zero_replacement_value = 0.5)

    expect_error(
      replace_zeros_constant(x, zero_replacement_value = 0.5),
      class = "micropraxis_state_error"
    )
  })

  test_that("replace_zeros_constant throws state_error on CLR-transformed data", {
    x <- test_dataset_clr()

    expect_error(
      replace_zeros_constant(x, zero_replacement_value = 0.5),
      class = "micropraxis_state_error"
    )
  })

  describe("validating zero_replacement_value", {
    it("rejects a negative value", {
      x <- micropraxis(counts = test_counts())

      expect_error(
        object = replace_zeros_constant(x, zero_replacement_value = -0.5),
        regexp = "zero_replacement_value must be a single positive finite number",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects a value of 0", {
      x <- micropraxis(counts = test_counts())

      expect_error(
        object = replace_zeros_constant(x, zero_replacement_value = 0),
        regexp = "zero_replacement_value must be a single positive finite number",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects TRUE rather than treating it as 1", {
      x <- micropraxis(counts = test_counts())

      expect_error(
        object = replace_zeros_constant(x, zero_replacement_value = TRUE),
        regexp = "zero_replacement_value must be a single positive finite number",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects a missing value, naming itself in the error", {
      x <- micropraxis(counts = test_counts())

      error <- expect_error(
        object = replace_zeros_constant(x, zero_replacement_value = NA_real_),
        regexp = "zero_replacement_value must be a single positive finite number",
        class = "micropraxis_assertion_error"
      )

      expect_identical(
        object = error$call[[1]],
        expected = quote(replace_zeros_constant)
      )
    })

    it("rejects more than one value", {
      x <- micropraxis(counts = test_counts())

      expect_error(
        object = replace_zeros_constant(x, zero_replacement_value = c(0.5, 1)),
        regexp = "zero_replacement_value must be a single positive finite number",
        class = "micropraxis_assertion_error"
      )
    })
  })

  # State mutations ------------------------------------------------------------

  test_that("replace_zeros_constant does not change data_type", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_constant(zero_replacement_value = 0.5)

    expect_identical(data_type(x), "counts")
  })

  test_that("replace_zeros_constant sets user_replaced_zeros", {
    x <- micropraxis(counts = test_counts())
    expect_false(attr(x, "micropraxis_state", exact = TRUE)$user_replaced_zeros)

    x <- x |> replace_zeros_constant(zero_replacement_value = 0.5)
    expect_true(attr(x, "micropraxis_state", exact = TRUE)$user_replaced_zeros)
  })

  # Provenance -----------------------------------------------------------------

  test_that("replace_zeros_constant records provenance step with arguments", {
    x <- micropraxis(
      counts = test_counts(),
      sample_data = test_sample_data()
    ) |>
      replace_zeros_constant(zero_replacement_value = 0.5)

    expect_provenance_step(
      x,
      step = "replace_zeros_constant",
      arguments = list(zero_replacement_value = 0.5)
    )
  })

  # Correctness ----------------------------------------------------------------

  test_that("replace_zeros_constant replaces zeros with the given value", {
    x <- micropraxis(
      counts = matrix(
        c(10.0, 0.0, 5.0, 3.0, 8.0, 1.0),
        nrow = 2,
        dimnames = list(
          c("sample_1", "sample_2"),
          c("asv_1", "asv_2", "asv_3")
        )
      )
    ) |>
      replace_zeros_constant(zero_replacement_value = 0.5)

    expect_equal(object = x$counts["sample_2", "asv_1"], expected = 0.5)
  })

  test_that("replace_zeros_constant does not modify non-zero values", {
    original <- test_counts()
    x <- micropraxis(counts = original) |>
      replace_zeros_constant(zero_replacement_value = 0.5)

    was_nonzero <- original != 0
    expect_equal(
      object = x$counts[was_nonzero],
      expected = original[was_nonzero]
    )
  })

  # NA handling ----------------------------------------------------------------

  test_that("replace_zeros_constant throws with bad dataset", {
    x <- micropraxis(counts = test_counts())
    x$counts[1, 1] <- NA

    expect_error(
      replace_zeros_constant(x, zero_replacement_value = 0.5),
      class = "micropraxis_assertion_error"
    )
  })

  describe("s3 method", {
    it("throws correct error for bad input classes", {
      x <- micropraxis(
        counts = test_counts(),
        sample_data = test_sample_data()
      ) |>
        test_divnet_community_estimates(~group)

      expect_error(
        replace_zeros_constant(x, zero_replacement_value = 0.5),
        class = "micropraxis_dispatch_error"
      )
    })
  })
})


describe("replacing zeros with LinDA method", {
  it("works", {
    x <- micropraxis(
      counts = matrix(
        # fmt: skip
        c(
          # sample 1: depth = 8
          2.0,  0.0, 6.0,
          # sample 2: depth = 4
          4.0,  0.0, 0.0,
          # sample 3: depth = 16
          10.0, 2.0, 4.0,
          # sample 4: depth = 3
          1.0,  1.0, 1.0
        ),
        nrow = 4,
        byrow = TRUE,
        dimnames = list(
          c("sample_1", "sample_2", "sample_3", "sample_4"),
          c("taxa_1", "taxa_2", "taxa_3")
        )
      )
    ) |>
      replace_zeros_linda()

    expect_equal(object = x$counts["sample_1", "taxa_2"], expected = 1.0)
    expect_equal(object = x$counts["sample_2", "taxa_2"], expected = 0.5)
    expect_equal(object = x$counts["sample_2", "taxa_3"], expected = 1)
  })

  describe("state guards", {
    it("refuses CLR-transformed data, naming itself in the error", {
      error <- expect_error(
        replace_zeros_linda(test_dataset_clr()),
        class = "micropraxis_state_error"
      )

      expect_identical(
        object = error$call[[1]],
        expected = quote(replace_zeros_linda)
      )
    })

    it("refuses data with no zeros, naming itself in the error", {
      x <- micropraxis(
        counts = matrix(
          c(1.0, 2.0, 3.0, 4.0, 5.0, 6.0),
          nrow = 2,
          dimnames = list(
            c("sample_1", "sample_2"),
            c("asv_1", "asv_2", "asv_3")
          )
        )
      )

      error <- expect_error(
        replace_zeros_linda(x),
        class = "micropraxis_state_error"
      )

      expect_identical(
        object = error$call[[1]],
        expected = quote(replace_zeros_linda)
      )
    })
  })

  describe("s3 method", {
    it("throws correct error for bad input classes", {
      x <- micropraxis(
        counts = test_counts(),
        sample_data = test_sample_data()
      ) |>
        test_divnet_community_estimates(~group)

      expect_error(
        replace_zeros_linda(x),
        class = "micropraxis_dispatch_error"
      )
    })
  })

  # TODO: the rest of the state/provenance/error tests.
})

describe("replacing zeros with zCompositions cmultRepl GBM", {
  it("works", {
    x <- micropraxis(
      counts = matrix(
        # fmt: skip
        c(
          # sample 1: depth = 8
          2.0,  0.0, 6.0,
          # sample 2: depth = 4
          4.0,  0.0, 0.0,
          # sample 3: depth = 16
          10.0, 2.0, 4.0,
          # sample 4: depth = 3
          1.0,  1.0, 1.0
        ),
        nrow = 4,
        byrow = TRUE,
        dimnames = list(
          c("sample_1", "sample_2", "sample_3", "sample_4"),
          c("taxa_1", "taxa_2", "taxa_3")
        )
      )
    )

    y <- replace_zeros_bayesian_multiplicative(x)

    expect_gt(object = y$counts["sample_1", "taxa_2"], expected = 0)
    expect_gt(object = y$counts["sample_2", "taxa_2"], expected = 0)
    expect_gt(object = y$counts["sample_2", "taxa_3"], expected = 0)
  })

  describe("state guards", {
    it("refuses CLR-transformed data, naming itself in the error", {
      error <- expect_error(
        replace_zeros_bayesian_multiplicative(test_dataset_clr()),
        class = "micropraxis_state_error"
      )

      expect_identical(
        object = error$call[[1]],
        expected = quote(replace_zeros_bayesian_multiplicative)
      )
    })

    it("refuses data with no zeros, naming itself in the error", {
      x <- micropraxis(
        counts = matrix(
          c(1.0, 2.0, 3.0, 4.0, 5.0, 6.0),
          nrow = 2,
          dimnames = list(
            c("sample_1", "sample_2"),
            c("asv_1", "asv_2", "asv_3")
          )
        )
      )

      error <- expect_error(
        replace_zeros_bayesian_multiplicative(x),
        class = "micropraxis_state_error"
      )

      expect_identical(
        object = error$call[[1]],
        expected = quote(replace_zeros_bayesian_multiplicative)
      )
    })
  })

  describe("when an imputed value is adjusted", {
    # sample_2's zero for asv_3 is imputed above asv_3's smallest observed
    # proportion (3 / 103, in sample_1), so it is adjusted.
    counts <- matrix(
      c(
        100, 0, 3,
        4, 1, 0,
        10, 2, 4,
        1, 1, 1
      ),
      nrow = 4,
      byrow = TRUE,
      dimnames = list(
        c("sample_1", "sample_2", "sample_3", "sample_4"),
        c("asv_1", "asv_2", "asv_3")
      )
    )

    it("lowers it to 65% of the feature's smallest observed proportion", {
      y <- replace_zeros_bayesian_multiplicative(micropraxis(counts))
      proportions <- y$counts / rowSums(y$counts)

      expect_equal(
        object = proportions["sample_2", "asv_3"],
        expected = 0.65 * 3 / 103
      )
    })

    it("does not print a count of adjusted imputations", {
      expect_no_message(
        replace_zeros_bayesian_multiplicative(micropraxis(counts))
      )
    })
  })

  describe("when a feature has positive counts in only one sample", {
    it("raises an assertion error naming the feature", {
      x <- micropraxis(
        counts = matrix(
          c(
            10, 5, 0,
            8, 6, 0,
            9, 4, 7
          ),
          nrow = 3,
          byrow = TRUE,
          dimnames = list(
            c("sample_1", "sample_2", "sample_3"),
            c("asv_1", "asv_2", "asv_3")
          )
        )
      )

      expect_error(
        replace_zeros_bayesian_multiplicative(x),
        regexp = "at least two samples, but these do not: asv_3\\.",
        class = "micropraxis_assertion_error"
      )
    })
  })

  describe("s3 method", {
    it("throws correct error for bad input classes", {
      x <- micropraxis(
        counts = test_counts(),
        sample_data = test_sample_data()
      ) |>
        test_divnet_community_estimates(~group)

      expect_error(
        replace_zeros_bayesian_multiplicative(x),
        class = "micropraxis_dispatch_error"
      )
    })
  })

  # TODO: the rest of the state/provenance/error tests.
})
