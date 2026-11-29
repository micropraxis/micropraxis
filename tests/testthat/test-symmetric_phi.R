# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("symmetric_phi", {
  describe("smoke test", {
    x <- micropraxis(
      counts = moving_pictures$counts[, 1:10],
      sample_data = moving_pictures$sample_data[
        rownames(moving_pictures$counts),
      ]
    )

    cutoffs <- seq(from = 0.01, to = 1, by = 0.01)

    it("gives correct class when running on micropraxis datasets", {
      x <- x |>
        replace_zeros_pseudocount(0.5) |>
        clr(base = exp(1)) |>
        symmetric_phi(
          cutoffs,
          permutation_count = 10,
          target_false_discovery_rate = 0.1
        )

      expect_s3_class(x, "micropraxis_proportionality")
      expect_s3_class(x, "micropraxis")
    })

    # Every list element is a public field, so changing these names is a
    # versioned change and must be deliberate.
    it("has exactly the documented fields", {
      result <- x |>
        replace_zeros_pseudocount(0.5) |>
        clr(base = exp(1)) |>
        symmetric_phi(
          cutoffs,
          permutation_count = 10,
          target_false_discovery_rate = 0.1
        )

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
    cutoffs <- 0.5

    it("requires a positive whole-number permutation count", {
      for (invalid_count in list(0, 1.5, NA_real_, Inf)) {
        expect_error(
          symmetric_phi(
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
        symmetric_phi(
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
    cutoffs <- 1

    it("returns Inf instead of the internal sentinel without replicates", {
      x <- micropraxis(counts = exp(degenerate_clr)) |>
        clr(base = exp(1))

      result <- symmetric_phi(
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

describe("symmetric_phi cutoff ordering", {
  # Keep the CLR input fixed so only the cutoff order varies.
  x <- test_dataset_clr()

  it("rejects decreasing cutoffs", {
    cutoff_values <- c(1, 0.5, 0.1)

    expect_error(
      object = symmetric_phi(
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

    expect_error(
      object = symmetric_phi(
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

    expect_error(
      object = symmetric_phi(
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

    result <- symmetric_phi(
      x,
      cutoffs = cutoff_values,
      permutation_count = 2,
      target_false_discovery_rate = 0.05
    )
    expect_equal(
      object = result$false_discovery_rates$cutoff,
      expected = c(0.1, 0.5, 1)
    )
  })

  it("accepts one cutoff", {
    result <- symmetric_phi(
      x,
      cutoffs = 0.5,
      permutation_count = 2,
      target_false_discovery_rate = 0.05
    )
    expect_equal(
      object = result$false_discovery_rates$cutoff,
      expected = 0.5
    )
  })
})

describe("symmetric_phi cutoff values", {
  x <- test_dataset_clr()

  # seq() produces values such as 0.30000000000000004 that do not survive a
  # round trip through character, so this guards against reading the reported
  # cutoffs back from anything but the numbers themselves.
  it("reports exactly the cutoffs it was given", {
    cutoff_values <- seq(from = 0.1, to = 1, by = 0.1)

    result <- symmetric_phi(
      x,
      cutoffs = cutoff_values,
      permutation_count = 2,
      target_false_discovery_rate = 0.05
    )
    expect_identical(
      object = result$false_discovery_rates$cutoff,
      expected = cutoff_values
    )
  })

  it("ignores names on the cutoffs", {
    result <- symmetric_phi(
      x,
      cutoffs = c("0.9" = 0.1, "0.1" = 0.5),
      permutation_count = 2,
      target_false_discovery_rate = 0.05
    )
    expect_identical(
      object = result$false_discovery_rates$cutoff,
      expected = c(0.1, 0.5)
    )
  })

  it("rejects missing cutoffs", {
    expect_error(
      object = symmetric_phi(
        x,
        cutoffs = c(0.1, NA, 0.5),
        permutation_count = 2,
        target_false_discovery_rate = 0.05
      ),
      regexp = "cutoffs must be a non-empty numeric vector of finite values",
      class = "micropraxis_assertion_error"
    )
  })

  it("rejects non-numeric cutoffs", {
    expect_error(
      object = symmetric_phi(
        x,
        cutoffs = c("0.1", "0.5"),
        permutation_count = 2,
        target_false_discovery_rate = 0.05
      ),
      regexp = "cutoffs must be a non-empty numeric vector of finite values",
      class = "micropraxis_assertion_error"
    )
  })

  it("rejects empty cutoffs", {
    expect_error(
      object = symmetric_phi(
        x,
        cutoffs = numeric(0),
        permutation_count = 2,
        target_false_discovery_rate = 0.05
      ),
      regexp = "cutoffs must be a non-empty numeric vector of finite values",
      class = "micropraxis_assertion_error"
    )
  })
})
