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
    it("returns an object with correct class hierarchy")
    it("sets method to aitchison")
    it("names distances matrix rows and columns are named by sample IDs")
  })

  describe("provenance tracking", {
    it("extends the provenance chain")
  })

  describe("correctness", {
    # Create a community_estimates object already in CLR state, for use in
    # aitchison_distance tests.
    #
    # CLR values are small integers, so expected Aitchison distances
    # (Euclidean distances in CLR space) can be verified by hand.
    #
    # community_estimate:
    #   sample_1: CLR = (-1,  0,  1) <- (1, 2, 4) log2-CLR
    #   sample_2: CLR = ( 1,  0, -1) <- (4, 2, 1) log2-CLR
    #
    # Expected Aitchison distance: d(sample_1, sample_2) = sqrt(8) = 2*sqrt(2)
    #
    # Replicate distances d(sample_1, sample_2):
    #   rep1: same as community_estimate              -> 2*sqrt(2)
    #   rep2: all zeros (uniform composition)         -> 0
    #   rep3: (-4, 0, 4) / ( 4, 0, -4) (wider spread) -> 8*sqrt(2)
    #   rep4: ( 1, 0,-1) / (-1, 0,  1) (swapped)      -> 2*sqrt(2)
    #
    make_clr_community_estimates <- function(method) {
      sample_ids <- c("sample_1", "sample_2")
      feature_ids <- c("asv_1", "asv_2", "asv_3")

      clr_mat <- function(values) {
        matrix(
          values,
          byrow = TRUE,
          nrow = 2,
          dimnames = list(sample_ids, feature_ids)
        )
      }

      new_community_estimates(
        community_estimate = clr_mat(c(-1, 0, 1, 1, 0, -1)),
        replicates = list(
          clr_mat(c(-1, 0, 1, 1, 0, -1)), # rep1: same as main -> 2*sqrt(2)
          clr_mat(c(0, 0, 0, 0, 0, 0)), #   rep2: uniform      -> 0
          clr_mat(c(-4, 0, 4, 4, 0, -4)), # rep3: wider spread -> 8*sqrt(2)
          clr_mat(c(1, 0, -1, -1, 0, 1)) #  rep4: swapped      -> 2*sqrt(2)
        ),
        method = method,
        data_type = "clr",
        sample_ids = sample_ids,
        feature_ids = feature_ids,
        provenance = list()
      )
    }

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
