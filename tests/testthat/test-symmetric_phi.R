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
        replace_zeros_constant(0.5) |>
        clr(log_base = exp(1)) |>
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
        replace_zeros_constant(0.5) |>
        clr(log_base = exp(1)) |>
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
    clr_dataset <- mpd |> clr(log_base = 2)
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
          class = "micropraxis_argument_error"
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
        class = "micropraxis_argument_error"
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
        class = "micropraxis_argument_error"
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
        class = "micropraxis_argument_error"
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
        class = "micropraxis_argument_error"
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
        class = "micropraxis_argument_error"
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
        clr(log_base = 2)

      expect_error(
        symmetric_phi(
          one_sample,
          cutoffs = cutoffs,
          permutation_count = 1,
          target_false_discovery_rate = 0.1
        ),
        regexp = "at least two samples",
        class = "micropraxis_argument_error"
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
        clr(log_base = exp(1))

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
      class = "micropraxis_argument_error"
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
      class = "micropraxis_argument_error"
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
      class = "micropraxis_argument_error"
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
      class = "micropraxis_argument_error"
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
      class = "micropraxis_argument_error"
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
      class = "micropraxis_argument_error"
    )
  })
})

describe("estimated false discovery rates", {
  # With this input and seed, the permutations give more discoveries than the
  # data at the largest cutoff, an uncapped rate of 1.4.
  it("caps them at 1", {
    set.seed(1)
    result <- symmetric_phi(
      reference_clr_dataset(),
      cutoffs = c(0.05, 0.5, 2),
      permutation_count = 5,
      target_false_discovery_rate = 0.5
    )

    expect_identical(
      object = result$false_discovery_rates$false_discovery_rate[3],
      expected = 1
    )
  })
})

describe("errors from symmetric_phi()", {
  it("name symmetric_phi() as the call when the cutoffs are rejected", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_constant(zero_replacement_value = 0.5) |>
      clr(log_base = 2)

    error <- expect_error(
      symmetric_phi(
        x,
        cutoffs = c(0.5, 0.1),
        permutation_count = 3,
        target_false_discovery_rate = 0.1
      ),
      regexp = "cutoffs must be in strictly increasing order",
      class = "micropraxis_argument_error"
    )

    expect_identical(
      object = error$call[[1]],
      expected = quote(symmetric_phi)
    )
  })
})

# Reference test (for checking reproducibility commitments): pins the output for
# a fixed input and seed, and the number and order of random draws through the
# next runif(1). A change here will needs a major bump.
#
# Outputs were computed manually. They're inline as magic numbers b/c we are
# pinning the results.
describe("reference output", {
  it("matches the pinned values for a fixed seed", {
    set.seed(1)
    result <- symmetric_phi(
      reference_clr_dataset(),
      cutoffs = c(0.05, 0.5, 2),
      permutation_count = 5,
      target_false_discovery_rate = 0.5
    )
    next_draw <- runif(1)

    feature_ids <- paste0("asv_", 1:4)
    expect_equal(
      object = result$values,
      expected = matrix(
        # fmt: skip
        c(
          0,           24.82452526, 0.05592508826, 24.11179246,
          24.82452526, 0,           15.40159186,   0.1008110215,
          0.05592508826, 15.40159186, 0,           54.82281251,
          24.11179246, 0.1008110215, 54.82281251,  0
        ),
        nrow = 4,
        byrow = TRUE,
        dimnames = list(feature_ids, feature_ids)
      ),
      tolerance = 1e-6
    )
    expect_equal(
      object = result$false_discovery_rates,
      expected = data.frame(
        cutoff = c(0.05, 0.5, 2),
        # Uncapped, the last rate is 1.4.
        false_discovery_rate = c(0, 0.5, 1)
      ),
      tolerance = 1e-6
    )
    expect_equal(object = result$cutoff, expected = 0.05)
    expect_identical(object = next_draw, expected = 0.23962941509671509)
  })
})

# The documentation says the phi_s values match propr's "phs" metric. The
# expected values are propr's, written by data-raw/oracles/propr.R (`just
# generate_propr_oracle`). The false discovery rates are not compared, since
# they depend on how each package draws its permutations from the random number
# generator.
describe("agreement with propr", {
  it("gives propr's phi_s values", {
    directory <- test_path("fixtures", "propr")
    counts <- utils::read.delim(
      file.path(directory, "counts.tsv"),
      row.names = "sample_id"
    ) |>
      as.matrix()
    expected <- utils::read.delim(
      file.path(directory, "symmetric_phi.tsv"),
      row.names = "feature_id"
    ) |>
      as.matrix()

    # A single cutoff always warns about the chosen cutoff; this test is about
    # the values only.
    result <- suppressWarnings(
      micropraxis(counts = counts) |>
        clr(log_base = exp(1)) |>
        symmetric_phi(
          cutoffs = 1,
          permutation_count = 1,
          target_false_discovery_rate = 0.5
        ),
      classes = "micropraxis_warning"
    )

    expect_equal(object = result$values, expected = expected)
  })
})

describe("as.data.frame for proportionality", {
  make_proportionality <- function(cutoff) {
    new_proportionality(
      values = matrix(
        c(0, 0.1, 0.5, 0.1, 0, Inf, 0.5, Inf, 0),
        nrow = 3,
        dimnames = list(
          c("asv_1", "asv_2", "asv_3"),
          c("asv_1", "asv_2", "asv_3")
        )
      ),
      false_discovery_rates = data.frame(
        cutoff = c(0.2, 0.6),
        false_discovery_rate = c(0.01, 0.2)
      ),
      cutoff = cutoff,
      provenance = new_provenance()
    )
  }

  it("has one row per pair of distinct features, each pair once", {
    expect_identical(
      object = as.data.frame(make_proportionality(cutoff = 0.2)),
      expected = data.frame(
        feature_id_1 = c("asv_1", "asv_1", "asv_2"),
        feature_id_2 = c("asv_2", "asv_3", "asv_3"),
        method = c("symmetric_phi", "symmetric_phi", "symmetric_phi"),
        value = c(0.1, 0.5, Inf),
        discovery = c(TRUE, FALSE, FALSE)
      )
    )
  })

  # symmetric_phi() counts a pair as a discovery only when its value is
  # strictly below the cutoff.
  it("does not count a pair whose value equals the cutoff as a discovery", {
    expect_identical(
      object = as.data.frame(make_proportionality(cutoff = 0.5))$discovery,
      expected = c(TRUE, FALSE, FALSE)
    )
  })

  it("marks discovery as NA for every pair when the cutoff is NA", {
    expect_identical(
      object = as.data.frame(make_proportionality(cutoff = NA_real_))$discovery,
      expected = c(NA, NA, NA)
    )
  })

  it("uses the given row names", {
    expect_identical(
      object = rownames(
        as.data.frame(
          make_proportionality(cutoff = 0.2),
          row.names = c("a", "b", "c")
        )
      ),
      expected = c("a", "b", "c")
    )
  })
})
