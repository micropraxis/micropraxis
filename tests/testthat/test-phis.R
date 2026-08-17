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
