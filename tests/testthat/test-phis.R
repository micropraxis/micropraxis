# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("phis", {
  describe("smoke test", {
    x <- micropraxis(
      counts = moving_pictures$counts[, 1:10],
      sample_data = moving_pictures$sample_data[
        rownames(moving_pictures$counts),
      ]
    )

    cutoffs <- seq(from = 0.01, to = 1, by = 0.01)
    names(cutoffs) <- cutoffs

    it("gives correct class when running on micropraxis datasets", {
      x <- x |>
        replace_zeros_pseudocount(0.5) |>
        clr(base = exp(1)) |>
        phis(cutoffs, permutation_count = 10, target_false_discovery_rate = 0.1)

      expect_s3_class(x, "micropraxis_proportionality")
      expect_s3_class(x, "micropraxis")
    })

    # Every list element is a public field, so changing these names is a
    # versioned change and must be deliberate.
    it("has exactly the documented fields", {
      result <- x |>
        replace_zeros_pseudocount(0.5) |>
        clr(base = exp(1)) |>
        phis(cutoffs, permutation_count = 10, target_false_discovery_rate = 0.1)

      expect_named(
        object = unclass(result),
        expected = c("values", "false_discovery_rates", "cutoff", "method")
      )
    })
  })

  describe("input validation", {
    counts <- matrix(
      c(1, 2, 3, 3, 2, 1),
      nrow = 2,
      byrow = TRUE,
      dimnames = list(c("sample_1", "sample_2"), c("asv_1", "asv_2", "asv_3"))
    )
    mpd <- micropraxis(counts = counts)
    clr_dataset <- mpd |> clr(base = 2)
    cutoffs <- c("0.5" = 0.5)

    it("requires a positive whole-number permutation count", {
      for (invalid_count in list(0, 1.5, NA_real_, Inf)) {
        expect_error(
          phis(
            clr_dataset,
            cutoffs = cutoffs,
            permutation_count = invalid_count,
            target_false_discovery_rate = 0.1
          ),
          regexp = "permutation_count",
          class = "micropraxis_assertion_error"
        )
      }
    })

    it("requires at least two samples", {
      one_sample <- micropraxis(
        counts = matrix(
          c(1, 2, 3),
          nrow = 1,
          dimnames = list("sample_1", c("asv_1", "asv_2", "asv_3"))
        )
      ) |>
        clr(base = 2)

      expect_error(
        phis(
          one_sample,
          cutoffs = cutoffs,
          permutation_count = 1,
          target_false_discovery_rate = 0.1
        ),
        regexp = "at least two samples",
        class = "micropraxis_assertion_error"
      )
    })
  })

  describe("degenerate pairs", {
    degenerate_clr <- matrix(
      c(-1, 1, 0, 0, 0, 0, 1, -1, 0),
      nrow = 3,
      byrow = TRUE,
      dimnames = list(
        c("sample_1", "sample_2", "sample_3"),
        c("asv_1", "asv_2", "asv_3")
      )
    )
    cutoffs <- c("1" = 1)

    it("returns Inf instead of the internal sentinel without replicates", {
      x <- micropraxis(counts = exp(degenerate_clr)) |>
        clr(base = exp(1))

      result <- phis(
        x,
        cutoffs = cutoffs,
        permutation_count = 1,
        target_false_discovery_rate = 0.1
      )

      expect_identical(result$values["asv_1", "asv_2"], Inf)
      expect_true(all(is.infinite(result$values) | result$values < 1e300))
    })
  })
})

describe("phis cutoff ordering", {
  # Keep the CLR input fixed so only the cutoff order varies.
  x <- test_dataset_clr()

  it("rejects decreasing cutoffs", {
    cutoff_values <- c(1, 0.5, 0.1)
    names(cutoff_values) <- cutoff_values # Keep the existing naming rule.

    expect_error(
      object = phis(
        x,
        cutoffs = cutoff_values,
        permutation_count = 2,
        target_false_discovery_rate = 0.05
      ),
      regexp = "cutoffs must be in strictly increasing order",
      class = "micropraxis_assertion_error"
    )
  })

  it("rejects misplaced cutoffs", {
    cutoff_values <- c(0.1, 1, 0.5)
    names(cutoff_values) <- cutoff_values

    expect_error(
      object = phis(
        x,
        cutoffs = cutoff_values,
        permutation_count = 2,
        target_false_discovery_rate = 0.05
      ),
      regexp = "cutoffs must be in strictly increasing order",
      class = "micropraxis_assertion_error"
    )
  })

  it("rejects repeated cutoffs", {
    cutoff_values <- c(0.1, 0.1, 0.5)
    names(cutoff_values) <- cutoff_values

    expect_error(
      object = phis(
        x,
        cutoffs = cutoff_values,
        permutation_count = 2,
        target_false_discovery_rate = 0.05
      ),
      regexp = "cutoffs must be in strictly increasing order",
      class = "micropraxis_assertion_error"
    )
  })

  it("accepts increasing cutoffs", {
    cutoff_values <- c(0.1, 0.5, 1)
    names(cutoff_values) <- cutoff_values

    result <- phis(
      x,
      cutoffs = cutoff_values,
      permutation_count = 2,
      target_false_discovery_rate = 0.05
    )
    expect_equal(
      object = result$false_discovery_rates$Cutoff,
      expected = c(0.1, 0.5, 1)
    )
  })

  it("accepts one cutoff", {
    cutoff_values <- 0.5
    names(cutoff_values) <- cutoff_values

    result <- phis(
      x,
      cutoffs = cutoff_values,
      permutation_count = 2,
      target_false_discovery_rate = 0.05
    )
    expect_equal(
      object = result$false_discovery_rates$Cutoff,
      expected = 0.5
    )
  })
})
