# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("symmetric_phi", {
  describe("smoke test", {
    x <- micropraxis(
      counts = moving_pictures$counts[, 1:10],
      sample_data = moving_pictures$sample_data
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

    it("rejects a target false discovery rate of 0", {
      expect_error(
        object = symmetric_phi(
          clr_dataset,
          cutoffs = cutoffs,
          permutation_count = 1,
          target_false_discovery_rate = 0
        ),
        regexp = "target_false_discovery_rate must be a single number",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects a target false discovery rate above 1", {
      expect_error(
        object = symmetric_phi(
          clr_dataset,
          cutoffs = cutoffs,
          permutation_count = 1,
          target_false_discovery_rate = 1.5
        ),
        regexp = "target_false_discovery_rate must be a single number",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects a missing target false discovery rate", {
      expect_error(
        object = symmetric_phi(
          clr_dataset,
          cutoffs = cutoffs,
          permutation_count = 1,
          target_false_discovery_rate = NA_real_
        ),
        regexp = "target_false_discovery_rate must be a single number",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects more than one target false discovery rate", {
      expect_error(
        object = symmetric_phi(
          clr_dataset,
          cutoffs = cutoffs,
          permutation_count = 1,
          target_false_discovery_rate = c(0.05, 0.1)
        ),
        regexp = "target_false_discovery_rate must be a single number",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects a non-numeric target false discovery rate", {
      expect_error(
        object = symmetric_phi(
          clr_dataset,
          cutoffs = cutoffs,
          permutation_count = 1,
          target_false_discovery_rate = "0.05"
        ),
        regexp = "target_false_discovery_rate must be a single number",
        class = "micropraxis_assertion_error"
      )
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

      # A single cutoff is always an edge of the cutoff grid, so the chosen
      # cutoff warns; this test is about the values only.
      result <- suppressWarnings(
        symmetric_phi(
          x,
          cutoffs = cutoffs,
          permutation_count = 1,
          target_false_discovery_rate = 0.1
        ),
        classes = "micropraxis_warning"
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

    # Whether the chosen cutoff lands on an edge of the grid (and warns)
    # depends on the permutations; this test is about accepting the input only.
    result <- suppressWarnings(
      symmetric_phi(
        x,
        cutoffs = cutoff_values,
        permutation_count = 2,
        target_false_discovery_rate = 0.05
      ),
      classes = "micropraxis_warning"
    )
    expect_equal(
      object = result$false_discovery_rates$cutoff,
      expected = c(0.1, 0.5, 1)
    )
  })

  it("accepts one cutoff", {
    # A single cutoff is always an edge of the cutoff grid, so the chosen
    # cutoff warns; this test is about accepting the input only.
    result <- suppressWarnings(
      symmetric_phi(
        x,
        cutoffs = 0.5,
        permutation_count = 2,
        target_false_discovery_rate = 0.05
      ),
      classes = "micropraxis_warning"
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

    # Whether the chosen cutoff lands on an edge of the grid (and warns)
    # depends on the permutations; this test is about the reported table only.
    result <- suppressWarnings(
      symmetric_phi(
        x,
        cutoffs = cutoff_values,
        permutation_count = 2,
        target_false_discovery_rate = 0.05
      ),
      classes = "micropraxis_warning"
    )
    expect_identical(
      object = result$false_discovery_rates$cutoff,
      expected = cutoff_values
    )
  })

  it("ignores names on the cutoffs", {
    # Whether the chosen cutoff lands on an edge of the grid (and warns)
    # depends on the permutations; this test is about the reported table only.
    result <- suppressWarnings(
      symmetric_phi(
        x,
        cutoffs = c("0.9" = 0.1, "0.1" = 0.5),
        permutation_count = 2,
        target_false_discovery_rate = 0.05
      ),
      classes = "micropraxis_warning"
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

  # phi_s is never negative, so no pair, real or permuted, falls below a
  # cutoff of 0 or less and its false discovery rate is exactly 0. Every pair
  # falls below a huge cutoff, so its false discovery rate is exactly 1. This
  # keeps the chosen cutoff independent of the random permutations.
  it("chooses the cutoff just before the first one reaching the target", {
    expect_no_warning(
      result <- symmetric_phi(
        x,
        cutoffs = c(0, 1e6),
        permutation_count = 2,
        target_false_discovery_rate = 0.5
      )
    )
    expect_identical(object = result$cutoff, expected = 0)
  })

  # The huge cutoff's false discovery rate is exactly 1 (see above), so a
  # target of 1 is reached there rather than never reached.
  it("accepts a target of 1 and counts a rate equal to it as reaching it", {
    expect_no_warning(
      result <- symmetric_phi(
        x,
        cutoffs = c(0, 1e6),
        permutation_count = 2,
        target_false_discovery_rate = 1
      )
    )
    expect_identical(object = result$cutoff, expected = 0)
  })

  it("chooses the largest cutoff with a warning when none reaches the target", {
    expect_warning(
      result <- symmetric_phi(
        x,
        cutoffs = c(-1, 0),
        permutation_count = 2,
        target_false_discovery_rate = 0.5
      ),
      regexp = "larger cutoffs might also stay below the target",
      class = "micropraxis_warning"
    )
    expect_identical(object = result$cutoff, expected = 0)
  })

  it("gives NA with a warning when the first cutoff reaches the target", {
    expect_warning(
      result <- symmetric_phi(
        x,
        cutoffs = c(1e6, 2e6),
        permutation_count = 2,
        target_false_discovery_rate = 0.5
      ),
      regexp = "smaller cutoffs might reach the target",
      class = "micropraxis_warning"
    )
    expect_identical(object = result$cutoff, expected = NA_real_)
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

describe("errors from symmetric_phi()", {
  it("name symmetric_phi() as the call when the cutoffs are rejected", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_pseudocount(value = 0.5) |>
      clr(base = 2)

    error <- expect_error(
      symmetric_phi(
        x,
        cutoffs = c(0.5, 0.1),
        permutation_count = 3,
        target_false_discovery_rate = 0.1
      ),
      regexp = "cutoffs must be in strictly increasing order",
      class = "micropraxis_assertion_error"
    )

    expect_identical(
      object = error$call[[1]],
      expected = quote(symmetric_phi)
    )
  })
})
