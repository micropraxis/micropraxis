# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

test_that("clr works", {
  test_that("clr on datasets works", {
    # State guards ---------------------------------------------------------------

    test_that("clr throws state_error when zeros exist and have not been replaced", {
      x <- micropraxis(
        counts = matrix(
          c(10.0, 0.0, 5.0, 3.0, 8.0, 1.0),
          nrow = 2,
          dimnames = list(
            c("sample_1", "sample_2"),
            c("asv_1", "asv_2", "asv_3")
          )
        )
      )

      expect_error(clr(x, log_base = 2), class = "micropraxis_state_error")
    })

    test_that("clr does not throw when data has no zeros and replace_zeros has not been called", {
      x <- micropraxis(
        counts = matrix(
          c(10.0, 1.0, 5.0, 3.0, 8.0, 1.0),
          nrow = 2,
          dimnames = list(
            c("sample_1", "sample_2"),
            c("asv_1", "asv_2", "asv_3")
          )
        )
      )

      expect_no_error(clr(x, log_base = 2))
    })

    test_that("clr throws state_error when data is already CLR-transformed", {
      x <- test_dataset_clr()

      expect_error(clr(x, log_base = 2), class = "micropraxis_state_error")
    })

    # State mutations ------------------------------------------------------------

    test_that("clr sets data_type to 'clr'", {
      x <- test_dataset_clr()

      expect_identical(data_type(x), "clr")
    })

    # Provenance -----------------------------------------------------------------

    test_that("clr records provenance step with arguments", {
      counts <- matrix(
        c(1.0, 2.0, 4.0, 4.0, 2.0, 1.0),
        nrow = 2,
        byrow = TRUE,
        dimnames = list(
          c("sample_1", "sample_2"),
          c("asv_1", "asv_2", "asv_3")
        )
      )

      x <- micropraxis(counts = counts) |>
        clr(log_base = 2)

      expect_provenance_step(x, step = "clr", arguments = list(log_base = 2))
    })

    # Correctness ----------------------------------------------------------------

    test_that("clr applies the CLR formula sample-wise", {
      counts <- matrix(
        c(1.0, 2.0, 4.0, 4.0, 2.0, 1.0),
        nrow = 2,
        byrow = TRUE,
        dimnames = list(
          c("sample_1", "sample_2"),
          c("asv_1", "asv_2", "asv_3")
        )
      )

      x <- micropraxis(counts = counts) |>
        clr(log_base = 2)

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

    # Error on bad input ---------------------------------------------------------

    test_that("clr throws if the input is bad", {
      x <- micropraxis(counts = test_counts()) |>
        replace_zeros_constant(zero_replacement_value = 0.5)

      # User messes with the internal table data
      x$counts[1, 1] <- NA

      # And we get an error!
      expect_error(clr(x, log_base = 2), class = "micropraxis_argument_error")
    })
  })

  test_that("clr on community estimates objects", {
    counts <- matrix(
      # fmt: skip
      c(
        # sample_1
        # log2(c(1, 2, 4)) = c(0, 1, 2); mean = 1; clr = c(-1, 0, 1)
        1, 2, 4,
        # sample_2
        # log2(c(4, 2, 1)) = c(2, 1, 0); mean = 1; clr = c(1, 0, -1)
        4, 2, 1
      ),
      byrow = TRUE,
      nrow = 2,
      dimnames = list(
        c("sample_1", "sample_2"),
        c("asv_1", "asv_2", "asv_3")
      )
    )

    make_divnet_community_estimates <- function() {
      # Each replicate uses counts where CLR(base=2) is easy to verify by eye.
      # CLR is scale-invariant, so converting to proportions first gives the same result.
      replicate_counts <- list(
        # Replicate 1: same shape as main counts
        # sample_1: (1, 2, 4) -> log2 = (0, 1, 2); mean = 1 -> CLR = (-1,  0,  1)
        # sample_2: (4, 2, 1) -> log2 = (2, 1, 0); mean = 1 -> CLR = ( 1,  0, -1)
        matrix(
          c(1, 2, 4, 4, 2, 1),
          byrow = TRUE,
          nrow = 2,
          dimnames = list(
            c("sample_1", "sample_2"),
            c("asv_1", "asv_2", "asv_3")
          )
        ),
        # Replicate 2: uniform -- all CLR values are zero
        # sample_1: (1, 1, 1) -> log2 = (0, 0, 0); mean = 0 -> CLR = (0, 0, 0)
        # sample_2: (1, 1, 1) -> log2 = (0, 0, 0); mean = 0 -> CLR = (0, 0, 0)
        matrix(
          c(1, 1, 1, 1, 1, 1),
          byrow = TRUE,
          nrow = 2,
          dimnames = list(
            c("sample_1", "sample_2"),
            c("asv_1", "asv_2", "asv_3")
          )
        ),
        # Replicate 3: wider spread using powers of 4
        # sample_1: (1, 4, 16) -> log2 = (0, 2, 4); mean = 2 -> CLR = (-2,  0,  2)
        # sample_2: (16, 4, 1) -> log2 = (4, 2, 0); mean = 2 -> CLR = ( 2,  0, -2)
        matrix(
          c(1, 4, 16, 16, 4, 1),
          byrow = TRUE,
          nrow = 2,
          dimnames = list(
            c("sample_1", "sample_2"),
            c("asv_1", "asv_2", "asv_3")
          )
        ),
        # Replicate 4: samples swapped relative to main counts
        # sample_1: (4, 2, 1) -> log2 = (2, 1, 0); mean = 1 -> CLR = ( 1,  0, -1)
        # sample_2: (1, 2, 4) -> log2 = (0, 1, 2); mean = 1 -> CLR = (-1,  0,  1)
        matrix(
          c(4, 2, 1, 1, 2, 4),
          byrow = TRUE,
          nrow = 2,
          dimnames = list(
            c("sample_1", "sample_2"),
            c("asv_1", "asv_2", "asv_3")
          )
        )
      )

      new_divnet_community_estimates(
        community_estimate = counts_to_proportions(counts),
        replicates = lapply(replicate_counts, counts_to_proportions),
        data_type = "proportions",
        sample_ids = rownames(counts),
        feature_ids = colnames(counts),
        sample_data = data.frame(row.names = rownames(counts)),
        provenance = new_provenance()
      )
    }

    test_that("clr gives the correct answer", {
      ce <- make_divnet_community_estimates()
      result <- ce |> clr(log_base = 2)

      # community_estimate: sample_1 = (1,2,4), sample_2 = (4,2,1) as proportions
      # CLR is scale-invariant so proportions give same result as raw counts
      test_that("community estimate is correct for sample_1", {
        expect_equal(
          object = result$community_estimate["sample_1", ],
          expected = c(asv_1 = -1, asv_2 = 0, asv_3 = 1)
        )
      })
      test_that("community estimate is correct for sample_2", {
        expect_equal(
          object = result$community_estimate["sample_2", ],
          expected = c(asv_1 = 1, asv_2 = 0, asv_3 = -1)
        )
      })

      # Replicate 1: same shape as community_estimate
      test_that("replicate 1 is correct for sample_1", {
        expect_equal(
          object = result$replicates[[1]]["sample_1", ],
          expected = c(asv_1 = -1, asv_2 = 0, asv_3 = 1)
        )
      })
      test_that("replicate 1 is correct for sample_2", {
        expect_equal(
          object = result$replicates[[1]]["sample_2", ],
          expected = c(asv_1 = 1, asv_2 = 0, asv_3 = -1)
        )
      })

      # Replicate 2: uniform -- all CLR values are zero
      test_that("replicate 2 is correct for sample_1", {
        expect_equal(
          object = result$replicates[[2]]["sample_1", ],
          expected = c(asv_1 = 0, asv_2 = 0, asv_3 = 0)
        )
      })
      test_that("replicate 2 is correct for sample_2", {
        expect_equal(
          object = result$replicates[[2]]["sample_2", ],
          expected = c(asv_1 = 0, asv_2 = 0, asv_3 = 0)
        )
      })

      # Replicate 3: powers of 4 -- wider spread
      test_that("replicate 3 is correct for sample_1", {
        expect_equal(
          object = result$replicates[[3]]["sample_1", ],
          expected = c(asv_1 = -2, asv_2 = 0, asv_3 = 2)
        )
      })
      test_that("replicate 3 is correct for sample_2", {
        expect_equal(
          object = result$replicates[[3]]["sample_2", ],
          expected = c(asv_1 = 2, asv_2 = 0, asv_3 = -2)
        )
      })

      # Replicate 4: samples swapped
      test_that("replicate 4 is correct for sample_1", {
        expect_equal(
          object = result$replicates[[4]]["sample_1", ],
          expected = c(asv_1 = 1, asv_2 = 0, asv_3 = -1)
        )
      })
      test_that("replicate 4 is correct for sample_2", {
        expect_equal(
          object = result$replicates[[4]]["sample_2", ],
          expected = c(asv_1 = -1, asv_2 = 0, asv_3 = 1)
        )
      })
    })

    test_that("it throws if data is already CLR transformed", {
      ce <- make_divnet_community_estimates() |> clr(log_base = 2)

      expect_error(clr(ce, log_base = 2), class = "micropraxis_state_error")
    })

    test_that("clr sets data_type to 'clr'", {
      ce <- make_divnet_community_estimates() |> clr(log_base = 2)

      expect_identical(object = data_type(ce), expected = "clr")
    })

    test_that("clr records provenance step with arguments", {
      ce <- make_divnet_community_estimates() |> clr(log_base = 2)

      expect_provenance_step(ce, step = "clr", arguments = list(log_base = 2))
    })
  })
})


describe("CLR implementation", {
  it("matches the previous row-wise implementation for random count tables", {
    # (A simple property test oracle)
    previous_do_clr <- function(counts, base) {
      t(apply(counts, 1, function(row) {
        log(row, base = base) - mean(log(row, base = base))
      }))
    }

    for (iteration in seq_len(20)) {
      sample_count <- sample(1:20, size = 1)
      feature_count <- sample(2:20, size = 1)
      counts <- matrix(
        runif(
          n = sample_count * feature_count,
          min = 0.001,
          max = 100000
        ),
        nrow = sample_count,
        ncol = feature_count
      )
      base <- sample(c(2, exp(1), 10), size = 1)

      expect_equal(
        object = do_clr(counts, log_base = base),
        expected = previous_do_clr(counts, base = base)
      )
    }
  })
})

describe("handling count tables of all dimensions", {
  describe("count tables with two features", {
    counts <- matrix(
      1:10,
      nrow = 5,
      ncol = 2,
      dimnames = list(
        paste0("sample_", 1:5),
        c("feature_1", "feature_2")
      )
    )

    it("works okay with clr on datasets", {
      result <- micropraxis(counts) |> clr(log_base = 2)

      expect_equal(sample_count(result), 5)
      expect_equal(feature_count(result), 2)
      expect_equal(sample_ids(result), rownames(counts))
      expect_equal(feature_ids(result), colnames(counts))
    })

    it("works okay with clr on community estimates objects", {
      result <- micropraxis(
        counts,
        sample_data = data.frame(
          group = c("A", "A", "B", "B", "B"),
          row.names = rownames(counts)
        )
      ) |>
        test_divnet_community_estimates(~group) |>
        clr(log_base = 2)

      expect_equal(sample_count(result), 5)
      expect_equal(feature_count(result), 2)
      expect_equal(sample_ids(result), rownames(counts))
      expect_equal(feature_ids(result), colnames(counts))
    })
  })
})

describe("CLR log-base consistency", {
  # Create the same test input for a community-estimate class.
  make_community_fixture <- function(constructor) {
    # Two samples with reversed abundance ratios.
    point_counts <- matrix(
      c(1, 2, 4, 4, 2, 1),
      nrow = 2,
      byrow = TRUE,
      dimnames = list(
        c("sample_1", "sample_2"),
        c("feature_1", "feature_2", "feature_3")
      )
    )

    # Squaring each count doubles its CLR value in any valid log base.
    wide_counts <- matrix(
      c(1, 4, 16, 16, 4, 1),
      nrow = 2,
      byrow = TRUE,
      dimnames = dimnames(point_counts)
    )

    # Convert each sample's counts to proportions that sum to 1.
    # This preserves the ratios and the expected CLR values.
    point <- point_counts / rowSums(point_counts)
    wide <- wide_counts / rowSums(wide_counts)

    # Construct the object directly, without fitting a community model.
    # Replicate 1 matches the point; replicate 2 has twice its CLR spread.
    constructor(
      community_estimate = point,
      replicates = list(point, wide),
      data_type = "proportions",
      sample_ids = rownames(point),
      feature_ids = colnames(point),
      sample_data = data.frame(row.names = rownames(point)),
      provenance = new_provenance()
    )
  }

  # Community-estimate classes share the community-estimate CLR method.
  constructors <- list(
    DivNet = new_divnet_community_estimates
  )

  # Hand-calculated base-2 CLR values for the point estimate.
  # sample_1: log2(c(1, 2, 4)) = c(0, 1, 2); mean = 1
  #           CLR = c(-1, 0, 1)
  # sample_2: log2(c(4, 2, 1)) = c(2, 1, 0); mean = 1
  #           CLR = c(1, 0, -1)
  expected_log2 <- matrix(
    c(-1, 0, 1, 1, 0, -1),
    nrow = 2,
    byrow = TRUE,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("feature_1", "feature_2", "feature_3")
    )
  )

  it("uses the requested base for the point and every replicate", {
    # Run the same checks for each class and each requested base.
    # Base 2 preserves existing behavior; e and 10 expose the original bug.
    for (constructor in constructors) {
      for (base in c(2, exp(1), 10)) {
        result <- clr(make_community_fixture(constructor), log_base = base)

        # Convert the hand-calculated log2 values to the requested base.
        # For example, natural-log CLR = log2 CLR multiplied by log(2).
        expected <- expected_log2 * log(2, base = base)

        # The point and first replicate should have identical CLR values.
        # The second replicate should have twice those values.
        expect_equal(object = result$community_estimate, expected = expected)
        expect_equal(object = result$replicates[[1]], expected = expected)
        expect_equal(object = result$replicates[[2]], expected = 2 * expected)

        # Confirm that the object is now marked as CLR-transformed.
        expect_equal(object = data_type(result), expected = "clr")
        # Confirm the base is recorded for downstream consumers.
        expect_equal(object = log_base(result), expected = base)

        # The latest provenance entry should record the requested base.
        last_step <- tail(provenance(result), n = 1L)[[1L]]
        expect_equal(object = last_step$arguments$log_base, expected = base)
      }
    }
  })

  it("rejects invalid bases on both public CLR input types", {
    # Positive counts ensure that zeros cannot cause an unrelated error.
    input_counts <- matrix(
      c(1, 2, 4, 4, 2, 1),
      nrow = 2,
      byrow = TRUE,
      dimnames = dimnames(expected_log2)
    )

    # Exercise the ordinary count-table and community-estimate methods.
    inputs <- list(
      micropraxis(input_counts),
      make_community_fixture(new_divnet_community_estimates)
    )

    # Cover missing and nonfinite values, invalid numeric bases,
    # multiple values, character input, and complex input.
    invalid_bases <- list(NULL, NA_real_, Inf, 0, -2, 1, c(2, 10), "2", 2 + 1i)

    for (input in inputs) {
      for (base in invalid_bases) {
        # Every invalid base should raise the intended validation error.
        # Check both its message and the package's argument-error class.
        expect_error(
          object = clr(input, log_base = base),
          regexp = "finite positive number other than 1",
          class = "micropraxis_argument_error"
        )
      }
    }
  })
})

describe("clr on unsupported objects", {
  it("throws a dispatch error", {
    expect_error(clr(123, log_base = 2), class = "micropraxis_dispatch_error")
  })
})

describe("errors from clr()", {
  it("name clr() as the call", {
    x <- test_dataset_zeros_absent()

    error <- expect_error(
      clr(x, log_base = 1),
      class = "micropraxis_argument_error"
    )

    expect_identical(object = error$call[[1]], expected = quote(clr))
  })
})
