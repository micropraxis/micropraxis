# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("aitchison distance", {
  describe("output structure", {
    describe("when run on dirichlet community estimates objects", {
      x <- make_clr_community_estimates(method = "dirichlet")
      result <- aitchison_distance(x)

      it("gives micropraxis_dissimilarite_estimate class", {
        expect_s3_class(result, "micropraxis_quantified_dissimilarity")
      })

      it("sets method to aitchison", {
        expect_equal(result$method, "aitchison")
      })

      it("sets names for values distances matrix rows and columns to sample IDs", {
        expect_equal(rownames(result$values), sample_ids(x))
        expect_equal(colnames(result$values), sample_ids(x))
      })

      it("sets names for variances distances matrix rows and columns to sample IDs", {
        expect_equal(rownames(result$variances), sample_ids(x))
        expect_equal(colnames(result$variances), sample_ids(x))
      })
    })
  })

  describe("provenance tracking", {
    it("extends the provenance chain", {
      result <- micropraxis(
        counts = test_counts(),
        sample_data = test_sample_data()
      ) |>
        dirichlet_community_estimates(replicates = 2, pseudocount = 0.5) |>
        clr(base = 2) |>
        aitchison_distance()

      expect_length(provenance(result), 4)
      expect_provenance_step(result, step = "aitchison_distance", args = list())
    })
  })

  describe("correctness", {
    describe("working with dirichlet community estimates", {
      ce <- make_clr_community_estimates(method = "dirichlet")
      result <- aitchison_distance(ce)

      it("calculates main values based on the mean of distances across replicates", {
        expect_equal(
          object = result$values["sample_1", "sample_2"],
          expected = mean(c(2 * sqrt(2), 0, 8 * sqrt(2), 2 * sqrt(2)))
        )
      })

      it("calculates variances based on the distances of the replicates", {
        expect_equal(
          object = result$variances["sample_1", "sample_2"],
          expected = var(c(2 * sqrt(2), 0, 8 * sqrt(2), 2 * sqrt(2)))
        )
      })
    })
  })
})
