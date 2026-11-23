# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("PCA", {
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

    it("works with divnet community estimates", {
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

    it("works with dirichlet community estimates", {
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

describe("PCA proportion of variance explained", {
  mpd <- micropraxis(
    counts = moving_pictures$counts[, 1:10],
    sample_data = moving_pictures$sample_data[
      rownames(moving_pictures$counts),
    ]
  ) |>
    replace_zeros_pseudocount(0.5)

  describe("on Dirichlet community estimates", {
    set.seed(1)
    x <- mpd |>
      dirichlet_community_estimates(replicates = 12, pseudocount = 0.5) |>
      clr(base = exp(1))
    result <- pca(x)

    it("is the mean of the per-replicate proportions", {
      per_replicate <- vapply(
        replicates(x),
        function(replicate) {
          eigenvalues <- stats::prcomp(replicate)$sdev^2
          eigenvalues / sum(eigenvalues)
        },
        numeric(10)
      )

      expect_equal(
        object = unname(proportion_explained(result)),
        expected = rowMeans(per_replicate)
      )
    })

    it("has entries in [0, 1] that sum to 1", {
      expect_true(all(proportion_explained(result) >= 0))
      expect_true(all(proportion_explained(result) <= 1))
      expect_equal(object = sum(proportion_explained(result)), expected = 1)
    })

    it("has one entry per PC, named like the score columns", {
      expect_equal(
        object = names(proportion_explained(result)),
        expected = colnames(result$values)
      )
    })
  })

  describe("on DivNet community estimates", {
    # Reuse Dirichlet replicates around a community estimate whose PCA differs
    # from any summary of the replicate PCAs, so the test can tell which one the
    # proportions come from. Running DivNet itself would be much slower.
    set.seed(1)
    dirichlet <- mpd |>
      dirichlet_community_estimates(replicates = 12, pseudocount = 0.5) |>
      clr(base = exp(1))
    x <- new_divnet_community_estimates(
      community_estimate = dirichlet$community_estimate,
      replicates = dirichlet$replicates,
      data_type = data_type(dirichlet),
      log_base = log_base(dirichlet),
      sample_ids = dirichlet$sample_ids,
      feature_ids = dirichlet$feature_ids,
      sample_data = dirichlet$sample_data,
      provenance = dirichlet$provenance
    )
    result <- pca(x)

    it("comes from the PCA of the community estimate", {
      eigenvalues <- stats::prcomp(community_estimate(x))$sdev^2

      expect_equal(
        object = unname(proportion_explained(result)),
        expected = eigenvalues / sum(eigenvalues)
      )
    })

    it("has one entry per PC, named like the score columns", {
      expect_equal(
        object = names(proportion_explained(result)),
        expected = colnames(result$values)
      )
    })
  })

  describe("when the data have zero total variance", {
    it("leaves zero-variance Dirichlet replicates out of the mean", {
      # Replicate 2 of this fixture is all zeros. The other three each have two
      # samples, so all of their variance lies on PC1. Sign alignment warns
      # about the constant replicate; that is not what is under test here.
      result <- suppressWarnings(
        pca(make_clr_community_estimates("dirichlet"))
      )

      expect_equal(
        object = proportion_explained(result),
        expected = c(PC1 = 1, PC2 = 0)
      )
    })
  })
})

describe("as.data.frame for PCA results", {
  values <- matrix(
    c(1, -1, 0.5, -0.5),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("PC1", "PC2"))
  )

  describe("for a quantified PCA result", {
    x <- new_quantified_pca(
      values = values,
      variances = matrix(
        c(0.1, 0.2, 0.3, 0.4),
        nrow = 2,
        dimnames = list(c("s1", "s2"), c("PC1", "PC2"))
      ),
      proportion_explained = c(PC1 = 0.8, PC2 = 0.2),
      provenance = new_provenance()
    )

    it("adds the score variances after the scores", {
      expect_identical(
        object = as.data.frame(x),
        expected = data.frame(
          Sample = c("s1", "s2"),
          PC1 = c(1, -1),
          PC2 = c(0.5, -0.5),
          PC1_variance = c(0.1, 0.2),
          PC2_variance = c(0.3, 0.4)
        )
      )
    })

    it("uses the given row names", {
      expect_identical(
        object = rownames(as.data.frame(x, row.names = c("a", "b"))),
        expected = c("a", "b")
      )
    })
  })
})
