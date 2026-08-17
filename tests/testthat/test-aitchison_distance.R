# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("aitchison distance", {
  describe("handling good and bad state", {
    it("throws assertion error if data is not a community estimates object", {
      x <- test_mpd_clr()
      expect_error(
        aitchison_distance(x),
        class = "micropraxis_dispatch_error",
        regex = "not defined"
      )
    })

    it("throws state_error if data is not CLR-transformed")
    it("throws if the input is bad")
  })

  describe("return value output structure", {
    x <- make_clr_community_estimates(method = "divnet")
    result <- aitchison_distance(x)

    it("returns an object with correct class hierarchy", {
      expect_s3_class(result, "micropraxis_dissimilarity_estimate")
    })

    it("sets method to aitchison", {
      expect_equal(result$method, "aitchison")
    })

    it("names distances matrix rows and columns are named by sample IDs", {
      expect_equal(rownames(result$values), sample_ids(x))
      expect_equal(colnames(result$values), sample_ids(x))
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
    describe("working with divnet community estimates", {
      ce <- make_clr_community_estimates(method = "divnet")
      result <- aitchison_distance(ce)

      it("calculates main values based on the fitted community", {
        expect_equal(
          object = result$values["sample_1", "sample_2"],
          expected = 2 * sqrt(2)
        )
      })

      it("calculates variances based on the distances of the replicates", {
        expect_equal(
          object = result$variances["sample_1", "sample_2"],
          expected = var(c(2 * sqrt(2), 0, 8 * sqrt(2), 2 * sqrt(2)))
        )
      })
    })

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

  describe("integration testing", {})
})
