# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# NOTE: these tests are a bit brittle since they're hardcoding in class
# hierarchies. But it's okay enough for now.

describe("class predicates", {
  describe("result predicates", {
    it("recognizes base and quantified result classes", {
      quantified_pca <- structure(
        list(),
        class = c(
          "micropraxis_quantified_pca",
          "micropraxis_pca",
          "micropraxis"
        )
      )

      expect_true(is_pca(quantified_pca))
      expect_true(is_quantified_pca(quantified_pca))
    })

    it("recognizes each result family", {
      dirichlet <- structure(
        list(),
        class = c(
          "micropraxis_dirichlet_community_estimates",
          "micropraxis_community_estimates",
          "micropraxis"
        )
      )

      expect_true(is_dirichlet_community_estimates(dirichlet))
    })

    it("recognizes quantified subclasses", {
      quantified_classes <- c(
        "micropraxis_quantified_permanova",
        "micropraxis_quantified_permdisp",
        "micropraxis_quantified_proportionality"
      )
      quantified_object <- structure(list(), class = quantified_classes)

      expect_true(is_quantified_permanova(quantified_object))
      expect_true(is_quantified_permdisp(quantified_object))
      expect_true(is_quantified_proportionality(quantified_object))
    })
  })
})
