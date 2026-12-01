# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("aitchison distance", {
  describe("handling good and bad state", {
    it("throws a dispatch error if the input is not a micropraxis object", {
      expect_error(
        aitchison_distance(matrix(1:4, nrow = 2)),
        class = "micropraxis_dispatch_error"
      )
    })
  })

  describe("output structure", {
    describe("when run on micropraxis objects", {
      x <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # sample 1
            1, 2, 4,

            # sample 2
            2, 4, 8
          ),
          nrow = 2,
          ncol = 3,
          byrow = TRUE,
          dimnames = list(
            paste0("sample_", 1:2),
            paste0("feature_", 1:3)
          )
        )
      ) |>
        clr(log_base = 2)

      result <- aitchison_distance(x)

      it("gives micropraxis_dissimilarite class", {
        expect_s3_class(result, "micropraxis_dissimilarity")
      })

      it("sets method to aitchison", {
        expect_equal(result$method, "aitchison")
      })

      it("sets names for values distances matrix rows and columns to sample IDs", {
        expect_equal(rownames(result$values), sample_ids(x))
        expect_equal(colnames(result$values), sample_ids(x))
      })

      # Every list element is a public field, so changing these names is a
      # versioned change and must be deliberate.
      it("has exactly the fields values and method", {
        expect_named(object = unclass(result), expected = c("values", "method"))
      })
    })

    describe("when run on divnet community estimates objects", {
      x <- make_clr_community_estimates(method = "divnet")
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

      it("has exactly the fields values, method, and variances", {
        expect_named(
          object = unclass(result),
          expected = c("values", "method", "variances")
        )
      })
    })
  })

  describe("provenance tracking", {
    it("extends the provenance chain of micropraxis objects", {
      result <- micropraxis(
        counts = test_counts(),
        sample_data = test_sample_data()
      ) |>
        replace_zeros_constant(zero_replacement_value = 0.5) |>
        clr(log_base = 2) |>
        aitchison_distance()

      expect_length(provenance(result), 4)
      expect_provenance_step(
        result,
        step = "aitchison_distance",
        arguments = list()
      )
    })

    it("extends the provenance chain of divnet community estimates", {
      result <- micropraxis(
        counts = test_counts(),
        sample_data = test_sample_data()
      ) |>
        test_divnet_community_estimates(~group) |>
        clr(log_base = 2) |>
        aitchison_distance()

      expect_length(provenance(result), 4)
      expect_provenance_step(
        result,
        step = "aitchison_distance",
        arguments = list()
      )
    })

    it("records the call as written for micropraxis objects", {
      result <- micropraxis(counts = test_counts()) |>
        replace_zeros_constant(zero_replacement_value = 0.5) |>
        clr(log_base = 2) |>
        aitchison_distance()

      output <- capture.output(print(provenance(result)))

      expect_identical(
        object = output[length(output)],
        expected = "  aitchison_distance() "
      )
    })

    it("records the call as written for divnet community estimates", {
      result <- micropraxis(
        counts = test_counts(),
        sample_data = test_sample_data()
      ) |>
        test_divnet_community_estimates(~group) |>
        clr(log_base = 2) |>
        aitchison_distance()

      output <- capture.output(print(provenance(result)))

      expect_identical(
        object = output[length(output)],
        expected = "  aitchison_distance() "
      )
    })
  })

  describe("correctness", {
    describe("working with micropraxis objects", {
      result <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # sample 1
            1, 2, 4,

            # sample 2
            8, 4, 2
          ),
          nrow = 2,
          ncol = 3,
          byrow = TRUE,
          dimnames = list(
            paste0("sample_", 1:2),
            paste0("feature_", 1:3)
          )
        )
      ) |>
        # will be -1, 0, 1, and 1, 0, -1 (see fixtures)
        clr(log_base = 2) |>
        aitchison_distance()

      expect_equal(
        result$values["sample_1", "sample_2"],
        2 * sqrt(2)
      )
    })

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
  })
})

describe("errors from aitchison_distance()", {
  it("name aitchison_distance() as the call", {
    x <- micropraxis(counts = test_counts())

    error <- expect_error(
      aitchison_distance(x),
      class = "micropraxis_state_error"
    )

    expect_identical(
      object = error$call[[1]],
      expected = quote(aitchison_distance)
    )
  })
})
