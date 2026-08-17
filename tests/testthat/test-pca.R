# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("PCA", {
  describe("running on CLR-transformed micropraxis objects", {
    x <- micropraxis(
      counts = moving_pictures$counts[, 1:10],
      sample_data = moving_pictures$sample_data[
        rownames(moving_pictures$counts),
      ]
    ) |>
      replace_zeros_pseudocount(0.5) |>
      clr(base = 2)

    it("has the correct class hierarchy", {
      result <- pca(x)

      expect_s3_class(result, "micropraxis_pca")
      expect_s3_class(result, "micropraxis")
    })
  })

  describe("running on CLR-tranformed community estimates objects", {
    # TODO: actually fill out tests and check for correctness this one (make_clr_community_estimates("dirichlet")) is
    # actually a good test for some of the weird stuff that can happen in SVD when
    # your data is weird.

    x <- micropraxis(
      counts = moving_pictures$counts[, 1:10],
      sample_data = moving_pictures$sample_data[
        rownames(moving_pictures$counts),
      ]
    )

    it("works with dirichlet community estimates", {
      x <- suppressMessages(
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

      expect_no_error(pca(x))
    })

    it("works with divnet community estimates", {
      x <- x |>
        dirichlet_community_estimates(
          replicates = 12,
          pseudocount = 0.5
        ) |>
        clr(base = exp(1))

      expect_no_error(pca(x))
    })

    it("has the correct class hierarchy", {
      result <- x |>
        dirichlet_community_estimates(
          replicates = 12,
          pseudocount = 0.5
        ) |>
        clr(base = exp(1)) |>
        pca()

      expect_s3_class(result, "micropraxis_quantified_pca")
      expect_s3_class(result, "micropraxis_pca")
      expect_s3_class(result, "micropraxis")
    })

    it("extends the provenance chain", {})
  })
})
