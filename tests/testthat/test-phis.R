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

    it("gives correct class when running on micropraxis mpd objects", {
      x <- x |>
        replace_zeros_pseudocount(0.5) |>
        clr(base = exp(1)) |>
        phis(cutoffs, permutation_count = 10, target_false_discovery_rate = 0.1)

      expect_s3_class(x, "micropraxis_proportionality")
      expect_s3_class(x, "micropraxis")
    })

    it("works with divnet community estimates", {
      x <-
        suppressMessages(
          divnet_community_estimates(
            x,
            formula = ~BodySite,
            base_taxa_index = 1,
            em_iterations = 10,
            em_burn = 5,
            mc_iterations = 10,
            mc_burn = 5,
            step_size = 0.01,
            zero_replacement_value = 0.5,
            bootstrap_replicates = 2
          )
        ) |>
        clr(base = exp(1))

      expect_no_error(phis(
        x,
        cutoffs = cutoffs,
        permutation_count = 10,
        target_false_discovery_rate = 0.1
      ))
    })

    it("works with dirichlet community estimates", {
      x <- x |>
        dirichlet_community_estimates(
          replicates = 12,
          pseudocount = 0.5
        ) |>
        clr(base = exp(1))

      expect_no_error(phis(
        x,
        cutoffs = cutoffs,
        permutation_count = 10,
        target_false_discovery_rate = 0.1
      ))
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
    clr_mpd <- mpd |> clr(base = 2)
    cutoffs <- c("0.5" = 0.5)

    it("requires a positive whole-number permutation count", {
      for (invalid_count in list(0, 1.5, NA_real_, Inf)) {
        expect_error(
          phis(
            clr_mpd,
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

    it("requires at least two features", {
      single_feature <- new_dirichlet_community_estimates(
        community_estimate = matrix(
          c(0, 0),
          nrow = 2,
          dimnames = list(c("sample_1", "sample_2"), "asv_1")
        ),
        replicates = list(
          matrix(
            c(0, 0),
            nrow = 2,
            dimnames = list(c("sample_1", "sample_2"), "asv_1")
          ),
          matrix(
            c(0, 0),
            nrow = 2,
            dimnames = list(c("sample_1", "sample_2"), "asv_1")
          )
        ),
        data_type = "clr",
        log_base = 2,
        sample_ids = c("sample_1", "sample_2"),
        feature_ids = "asv_1",
        sample_data = data.frame(row.names = c("sample_1", "sample_2")),
        provenance = new_provenance()
      )

      expect_error(
        phis(
          single_feature,
          cutoffs = cutoffs,
          permutation_count = 1,
          target_false_discovery_rate = 0.1
        ),
        regexp = "at least two features",
        class = "micropraxis_assertion_error"
      )
    })

    it("requires at least two replicates on the replicate path", {
      one_replicate <- mpd |>
        dirichlet_community_estimates(replicates = 1, pseudocount = 0.5) |>
        clr(base = 2)

      expect_error(
        phis(
          one_replicate,
          cutoffs = cutoffs,
          permutation_count = 1,
          target_false_discovery_rate = 0.1
        ),
        regexp = "at least two replicates",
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

    it("returns Inf and NA variance if any replicate is degenerate", {
      non_degenerate_clr <- degenerate_clr
      non_degenerate_clr[, "asv_2"] <- degenerate_clr[, "asv_1"]
      x <- new_dirichlet_community_estimates(
        community_estimate = degenerate_clr,
        replicates = list(degenerate_clr, non_degenerate_clr),
        data_type = "clr",
        log_base = 2,
        sample_ids = rownames(degenerate_clr),
        feature_ids = colnames(degenerate_clr),
        sample_data = data.frame(row.names = rownames(degenerate_clr)),
        provenance = new_provenance()
      )

      result <- phis(
        x,
        cutoffs = cutoffs,
        permutation_count = 1,
        target_false_discovery_rate = 0.1
      )

      expect_identical(result$values["asv_1", "asv_2"], Inf)
      pair_variance <- result$variances["asv_1", "asv_2"]
      expect_true(is.na(pair_variance) && !is.nan(pair_variance))
      expect_true(all(is.infinite(result$values) | result$values < 1e300))
    })
  })

  describe("output structure", {
    cutoffs <- seq(from = 0.01, to = 1, by = 0.01)
    names(cutoffs) <- cutoffs

    x <- micropraxis(
      counts = moving_pictures$counts[, 1:10],
      sample_data = moving_pictures$sample_data[
        rownames(moving_pictures$counts),
      ]
    ) |>
      dirichlet_community_estimates(
        replicates = 12,
        pseudocount = 0.5
      ) |>
      clr(base = exp(1)) |>
      phis(
        cutoffs = cutoffs,
        permutation_count = 10,
        target_false_discovery_rate = 0.1
      )

    it("extends the provenance chain", {
      expect_length(provenance(x), 4)
      expect_provenance_step(
        x,
        step = "phis",
        args = list(
          cutoffs = cutoffs,
          permutation_count = 10,
          target_false_discovery_rate = 0.1
        )
      )
    })

    it("has the correct class hierarchy", {
      expect_s3_class(x, "micropraxis_quantified_proportionality")
      expect_s3_class(x, "micropraxis_proportionality")
      expect_s3_class(x, "micropraxis")
    })
  })
})

describe("phis cutoff ordering", {
  # Keep the CLR input fixed so only the cutoff order varies.
  x <- test_mpd_clr()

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
