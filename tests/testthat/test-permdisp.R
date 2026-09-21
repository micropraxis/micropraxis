# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("group_by", {
  it("works if one of the levels only has a single row in the data", {
    data <- matrix(
      # fmt: skip
      c(
        # sample 1
        1, 10,
        # sample 2
        2, 20,
        # sample 3
        3, 30
      ),
      nrow = 3,
      ncol = 2,
      byrow = TRUE,
      dimnames = list(
        Sample = c("Sample_1", "Sample_2", "Sample_3"),
        Feature = c("Feature_1", "Feature_2")
      )
    )

    metadata <- data.frame(
      group = c("A", "B", "B"),
      row.names = c("Sample_1", "Sample_2", "Sample_3")
    )

    result <- group_by(data, metadata, "group")

    expect_equal(length(result), 2)
    # It doesn't collapse anything down to a vector
    expect_s3_class(result[[1]], "data.frame")
    expect_s3_class(result[[2]], "data.frame")

    expect_equal(
      result[[1]],
      data.frame(
        Feature_1 = 1,
        Feature_2 = 10,
        row.names = "Sample_1"
      )
    )

    expect_equal(
      result[[2]],
      data.frame(
        Feature_1 = c(2, 3),
        Feature_2 = c(20, 30),
        row.names = c("Sample_2", "Sample_3")
      )
    )
  })

  describe("when there are more samples and groups in metadata than in data", {
    it("only includes samples and levels in the actual data", {
      data <- matrix(
        # fmt: skip
        c(
          # sample 1
          1, 10,
          # sample 2
          2, 20,
          # sample 3
          3, 30
        ),
        nrow = 3,
        ncol = 2,
        byrow = TRUE,
        dimnames = list(
          Sample = c("Sample_1", "Sample_2", "Sample_3"),
          Feature = c("Feature_1", "Feature_2")
        )
      )

      metadata <- data.frame(
        group = c("A", "B", "B", "C"),
        row.names = c("Sample_1", "Sample_2", "Sample_3", "Sample_4")
      )

      result <- group_by(data, metadata, "group")

      expect_equal(length(result), 2)

      expect_equal(
        result[[1]],
        data.frame(
          Feature_1 = 1,
          Feature_2 = 10,
          row.names = "Sample_1"
        )
      )

      expect_equal(
        result[[2]],
        data.frame(
          Feature_1 = c(2, 3),
          Feature_2 = c(20, 30),
          row.names = c("Sample_2", "Sample_3")
        )
      )

      it("only includes present levels in the names", {
        expect_equal(names(result), c("A", "B"))
      })
    })
  })

  describe("when there are samples in the data not present in the metadata", {
    it("throws", {
      data <- matrix(
        # fmt: skip
        c(
          # sample 1
          1, 10,
          # sample 2
          2, 20,
          # sample 3
          3, 30,
          # sample 4
          4, 40
        ),
        nrow = 4,
        ncol = 2,
        byrow = TRUE,
        dimnames = list(
          Sample = c("Sample_1", "Sample_2", "Sample_3", "Sample_4"),
          Feature = c("Feature_1", "Feature_2")
        )
      )

      metadata <- data.frame(
        group = c("A", "B", "B"),
        row.names = c("Sample_1", "Sample_2", "Sample_3")
      )

      expect_error(
        group_by(data, metadata, "group"),
        class = "micropraxis_internal_error"
      )
    })
  })
})


describe("permdisp", {
  example_mpd_object <- micropraxis(
    counts = moving_pictures$counts[, 1:20],
    sample_data = moving_pictures$sample_data[
      rownames(moving_pictures$counts),
    ]
  )

  DIRICHLET_REPLICATES <- 3

  describe("with micropraxis objects", {
    x <- example_mpd_object |>
      replace_zeros_pseudocount(0.5) |>
      clr(base = exp(1))

    it("has the correct class hierarchy", {
      result <- permdisp(
        x,
        grouping_variable = "BodySite",
        permutation_count = 10,
        ordination_max_dimensions = 10
      )

      expect_s3_class(result, "micropraxis_permdisp")
      expect_s3_class(result, "micropraxis")
      # Semi silly test, but ensures we're at least using the p_value helper to
      # get the same correction for both this and the permanova test.
      expect_equal(
        object = result$p_value,
        expected = do_p_value(
          f_value = result$f_value,
          f_null = result$f_values_null_distribution
        )
      )
    })
  })

  describe("with divnet community estimates", {
    it("throws a dispatch error", {
      x <- make_clr_community_estimates(method = "divnet")

      expect_error(
        permdisp(
          x,
          grouping_variable = "BodySite",
          permutation_count = 10,
          ordination_max_dimensions = 10
        ),
        class = "micropraxis_dispatch_error"
      )
    })
  })

  describe("with dirichlet community estimates", {
    x <- example_mpd_object |>
      dirichlet_community_estimates(
        replicates = DIRICHLET_REPLICATES,
        pseudocount = 0.5
      ) |>
      clr(base = exp(1))

    it("runs without error", {
      testthat::expect_no_error(permdisp(
        x,
        grouping_variable = "BodySite",
        permutation_count = 10,
        ordination_max_dimensions = 10
      ))
    })

    it("has the correct class hierarchy", {
      result <- permdisp(
        x,
        grouping_variable = "BodySite",
        permutation_count = 10,
        ordination_max_dimensions = 10
      )

      expect_s3_class(result, "micropraxis_quantified_permdisp")
      expect_s3_class(result, "micropraxis_permdisp")
      expect_s3_class(result, "micropraxis")
      # Semi silly test, but ensures we're at least using the p_value helper to
      # get the same correction for both this and the permanova test.
      expect_equal(
        object = result$p_value,
        expected = do_p_value(
          f_value = result$f_value_mean,
          f_null = result$f_values_null_distribution
        )
      )
    })

    it("extends the provenance chain", {
      result <- permdisp(
        x,
        grouping_variable = "BodySite",
        permutation_count = 10,
        ordination_max_dimensions = 10
      )

      expect_length(provenance(result), 4)
      expect_provenance_step(
        result,
        step = "permdisp",
        args = list(
          grouping_variable = "BodySite",
          permutation_count = 10,
          ordination_max_dimensions = 10
        )
      )
    })

    describe("edge cases with the grouping variable", {
      starting_data <- function(take_these_samples) {
        counts <- moving_pictures$counts[take_these_samples, , drop = FALSE]
        features_with_zero_counts <- zero_count_features(counts)

        if (length(features_with_zero_counts) > 0) {
          counts <- counts[, -features_with_zero_counts, drop = FALSE]
        }

        sample_data <- moving_pictures$sample_data[
          take_these_samples,
          ,
          drop = FALSE
        ]

        micropraxis(counts = counts, sample_data = sample_data) |>
          dirichlet_community_estimates(
            replicates = DIRICHLET_REPLICATES,
            pseudocount = 0.5
          ) |>
          clr(base = exp(1))
      }

      describe("the grouping variable has only one level", {
        it("fails if there is a single sample", {
          # One gut sample
          x <- starting_data(take_these_samples = "L1S8")

          testthat::expect_error(
            permdisp(
              x,
              grouping_variable = "BodySite",
              permutation_count = 10,
              ordination_max_dimensions = 10
            ),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if there are multiple samples", {
          # Two gut samples, still only one level in the grouping variable
          x <- starting_data(take_these_samples = c("L1S8", "L1S57"))

          testthat::expect_error(
            permdisp(
              x,
              grouping_variable = "BodySite",
              permutation_count = 10,
              ordination_max_dimensions = 10
            ),
            class = "micropraxis_assertion_error"
          )
        })
      })

      describe("when the grouping variable has two levels", {
        it("fails if each level has only one sample", {
          # One gut, one left palm
          x <- starting_data(c("L1S8", "L2S155"))
          lvls <- sample_data(x)[, "BodySite"] |>
            unique() |>
            sort()
          stopifnot(isTRUE(all.equal(lvls, c("gut", "left palm"))))

          expect_error(
            permdisp(
              x,
              grouping_variable = "BodySite",
              permutation_count = 10,
              ordination_max_dimensions = 10
            ),
            class = "micropraxis_assertion_error"
          )

          # It mentions the bad level
          expect_error(
            permdisp(
              x,
              grouping_variable = "BodySite",
              permutation_count = 10,
              ordination_max_dimensions = 10
            ),
            regexp = "gut, left palm"
          )
        })

        it("fails even if only one level has a single sample", {
          # Two gut, one left palm
          x <- starting_data(c("L1S8", "L1S57", "L2S155"))
          level_counts <- sample_data(x)[, "BodySite"] |> table()
          stopifnot(isTRUE(all.equal(
            level_counts,
            table(c("gut", "gut", "left palm"))
          )))

          expect_error(
            permdisp(
              x,
              grouping_variable = "BodySite",
              permutation_count = 10,
              ordination_max_dimensions = 10
            ),
            class = "micropraxis_assertion_error"
          )

          # It mentions the bad level
          expect_error(
            permdisp(
              x,
              grouping_variable = "BodySite",
              permutation_count = 10,
              ordination_max_dimensions = 10
            ),
            regexp = "left palm"
          )
        })

        it("works okay as long as each level has at least 2 samples", {
          # Two gut, two left palm

          # TODO: why does three guts work?

          x <- starting_data(c("L1S8", "L1S57", "L2S155", "L2S175"))
          level_counts <- sample_data(x)[, "BodySite"] |> table()
          stopifnot(isTRUE(all.equal(
            level_counts,
            table(c("gut", "gut", "left palm", "left palm"))
          )))

          expect_no_error({
            # suppress warnings because the ANOVA will give tons of them for this data set
            suppressWarnings(permdisp(
              x,
              grouping_variable = "BodySite",
              permutation_count = 10,
              ordination_max_dimensions = 10
            ))
          })
        })
      })
    })
  })
})
