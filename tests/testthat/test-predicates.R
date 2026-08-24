# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# NOTE: these tests are a bit brittle since they're hardcoding in class
# hierarchies. But it's okay enough for now.

describe("class predicates", {
  describe("result predicates", {
    it("recognizes base and quantified result classes", {
      quantified_alpha <- structure(
        list(),
        class = c(
          "micropraxis_quantified_alpha",
          "micropraxis_alpha",
          "micropraxis"
        )
      )
      quantified_pca <- structure(
        list(),
        class = c(
          "micropraxis_quantified_pca",
          "micropraxis_pca",
          "micropraxis"
        )
      )

      expect_true(is_alpha(quantified_alpha))
      expect_true(is_quantified_alpha(quantified_alpha))
      expect_true(is_pca(quantified_pca))
      expect_true(is_quantified_pca(quantified_pca))
      expect_true(is_micropraxis(quantified_alpha))
    })

    it("recognizes each result family", {
      objects <- list(
        dissimilarity = structure(
          list(),
          class = c("micropraxis_dissimilarity", "micropraxis")
        ),
        community_estimates = structure(
          list(),
          class = c("micropraxis_community_estimates", "micropraxis")
        ),
        dirichlet = structure(
          list(),
          class = c(
            "micropraxis_dirichlet_community_estimates",
            "micropraxis_community_estimates",
            "micropraxis"
          )
        ),
        divnet = structure(
          list(),
          class = c(
            "micropraxis_divnet_community_estimates",
            "micropraxis_community_estimates",
            "micropraxis"
          )
        ),
        linda = structure(
          list(),
          class = c("micropraxis_linda", "micropraxis")
        ),
        permanova = structure(
          list(),
          class = c("micropraxis_permanova", "micropraxis")
        ),
        permdisp = structure(
          list(),
          class = c("micropraxis_permdisp", "micropraxis")
        ),
        proportionality = structure(
          list(),
          class = c("micropraxis_proportionality", "micropraxis")
        )
      )

      expect_true(is_dissimilarity(objects$dissimilarity))
      expect_true(is_community_estimates(objects$community_estimates))
      expect_true(is_dirichlet_community_estimates(objects$dirichlet))
      expect_true(is_divnet_community_estimates(objects$divnet))
      expect_true(is_linda(objects$linda))
      expect_true(is_permanova(objects$permanova))
      expect_true(is_permdisp(objects$permdisp))
      expect_true(is_proportionality(objects$proportionality))
    })

    it("recognizes quantified subclasses", {
      quantified_classes <- c(
        "micropraxis_quantified_dissimilarity",
        "micropraxis_quantified_permanova",
        "micropraxis_quantified_permdisp",
        "micropraxis_quantified_proportionality"
      )
      quantified_object <- structure(list(), class = quantified_classes)

      expect_true(is_quantified_dissimilarity(quantified_object))
      expect_true(is_quantified_permanova(quantified_object))
      expect_true(is_quantified_permdisp(quantified_object))
      expect_true(is_quantified_proportionality(quantified_object))
    })
  })

  describe("supporting classes", {
    it("recognizes package data, state, and provenance classes", {
      mpd <- structure(list(), class = c("micropraxis_mpd", "micropraxis"))
      state <- structure(list(), class = c("micropraxis_state", "micropraxis"))
      provenance <- structure(
        list(),
        class = c("micropraxis_provenance", "micropraxis")
      )

      expect_true(is_mpd(mpd))
      expect_true(is_state(state))
      expect_true(is_provenance(provenance))
    })

    it("recognizes micropraxis condition classes", {
      assertion_error <- structure(
        list(),
        class = c("micropraxis_assertion_error", "micropraxis_error")
      )
      state_error <- structure(list(), class = "micropraxis_state_error")
      internal_error <- structure(list(), class = "micropraxis_internal_error")
      dispatch_error <- structure(list(), class = "micropraxis_dispatch_error")
      warning <- structure(list(), class = "micropraxis_warning")
      message <- structure(list(), class = "micropraxis_message")

      expect_true(is_assertion_error(assertion_error))
      expect_true(is_state_error(state_error))
      expect_true(is_internal_error(internal_error))
      expect_true(is_dispatch_error(dispatch_error))
      expect_true(is_micropraxis_error(assertion_error))
      expect_true(is_micropraxis_warning(warning))
      expect_true(is_micropraxis_message(message))
    })
  })

  describe("non-matching objects", {
    it("returns false for an ordinary object", {
      expect_false(is_micropraxis(list()))
      expect_false(is_alpha(list()))
      expect_false(is_quantified_alpha(list()))
    })
  })
})
