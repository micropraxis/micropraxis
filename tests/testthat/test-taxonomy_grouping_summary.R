# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("taxonomy_grouping_summary", {
  describe("result structure", {
    result <- taxonomy_grouping_summary(
      taxonomy_test_dataset(),
      level = "genus"
    )

    it("is a micropraxis_taxonomy_grouping_summary with the documented fields", {
      expect_identical(
        object = class(result),
        expected = c("micropraxis_taxonomy_grouping_summary", "micropraxis")
      )
      expect_identical(
        object = names(result),
        expected = c("level", "overall", "groups")
      )
      expect_identical(object = result$level, expected = "genus")
    })

    it("has no provenance", {
      expect_error(
        object = provenance(result),
        class = "micropraxis_dispatch_error"
      )
    })
  })

  describe("overall", {
    it("counts features before and after, and the unassigned ones", {
      result <- taxonomy_grouping_summary(
        taxonomy_test_dataset(),
        level = "genus"
      )

      expect_identical(
        object = result$overall,
        expected = data.frame(
          feature_count_before = 4L,
          feature_count_after = 3L,
          unassigned_feature_count_before = 3L,
          unassigned_feature_count_after = 2L,
          read_count = 14,
          unassigned_read_count = 8,
          unassigned_read_fraction = 8 / 14
        )
      )
    })

    it("counts a feature unassigned at a higher level as unassigned", {
      result <- taxonomy_grouping_summary(
        taxonomy_test_dataset(),
        level = "phylum"
      )

      # Only f3 is NA at phylum.
      expect_identical(
        object = result$overall$unassigned_feature_count_before,
        expected = 1L
      )
      expect_identical(
        object = result$overall$unassigned_read_count,
        expected = 5
      )
    })

    it("agrees with the features group_features_by_taxonomy() produces", {
      x <- taxonomy_test_dataset()
      result <- taxonomy_grouping_summary(x, level = "genus")
      grouped <- group_features_by_taxonomy(x, level = "genus")

      expect_identical(
        object = result$overall$feature_count_after,
        expected = feature_count(grouped)
      )
      expect_identical(
        object = result$overall$unassigned_feature_count_after,
        expected = sum(is.na(grouped$taxonomy[, "genus"]))
      )
    })
  })

  describe("by group", {
    it("reports each group of samples", {
      result <- taxonomy_grouping_summary(
        taxonomy_test_dataset(),
        level = "genus",
        group_by = "group"
      )

      # Group "a" observes f2, f3, f4, which group into two features, all
      # unassigned. Group "z" observes f1 and f3, and only s1's 1 read of f3
      # is unassigned.
      expect_identical(
        object = result$groups,
        expected = data.frame(
          sample_count = c(2L, 2L),
          read_count = c(7, 7),
          observed_feature_count_before = c(3L, 2L),
          observed_feature_count_after = c(2L, 2L),
          unassigned_read_count = c(7, 1),
          unassigned_read_fraction = c(1, 1 / 7),
          row.names = c("a", "z")
        )
      )
    })

    it("has no group table without group_by", {
      result <- taxonomy_grouping_summary(
        taxonomy_test_dataset(),
        level = "genus"
      )

      expect_null(object = result$groups)
    })
  })

  describe("validation", {
    it("rejects a level that is not in the taxonomy", {
      expect_error(
        object = taxonomy_grouping_summary(
          taxonomy_test_dataset(),
          level = "species"
        ),
        regexp = "must be present in the taxonomy",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects a dataset without a taxonomy", {
      expect_error(
        object = taxonomy_grouping_summary(
          statistics_test_dataset(),
          level = "genus"
        ),
        class = "micropraxis_argument_error"
      )
    })

    it("rejects a dataset whose features are already grouped", {
      grouped <- group_features_by_taxonomy(
        taxonomy_test_dataset(),
        level = "genus"
      )

      expect_error(
        object = taxonomy_grouping_summary(grouped, level = "genus"),
        class = "micropraxis_state_error"
      )
    })

    it("rejects NA values in the grouping column", {
      x <- taxonomy_test_dataset()
      x$sample_data$group[[2]] <- NA

      expect_error(
        object = taxonomy_grouping_summary(
          x,
          level = "genus",
          group_by = "group"
        ),
        regexp = "is NA for 1 sample",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects data that are not counts", {
      x <- taxonomy_test_dataset() |>
        replace_zeros_constant(zero_replacement_value = 0.5) |>
        clr(log_base = 2)

      expect_error(
        object = taxonomy_grouping_summary(x, level = "genus"),
        class = "micropraxis_state_error"
      )
    })

    it("rejects objects that are not datasets", {
      expect_error(
        object = taxonomy_grouping_summary(matrix(1:4, 2, 2), level = "genus"),
        class = "micropraxis_dispatch_error"
      )
    })
  })

  describe("as.data.frame", {
    x <- taxonomy_test_dataset()
    grouped_result <- as.data.frame(
      taxonomy_grouping_summary(x, level = "genus", group_by = "group")
    )

    it("puts the group labels and the level in columns", {
      expect_identical(
        object = names(grouped_result),
        expected = c(
          "group",
          "level",
          "sample_count",
          "read_count",
          "observed_feature_count_before",
          "observed_feature_count_after",
          "unassigned_read_count",
          "unassigned_read_fraction"
        )
      )
      expect_identical(object = grouped_result$group, expected = c("a", "z"))
      expect_identical(
        object = grouped_result$level,
        expected = c("genus", "genus")
      )
      expect_identical(
        object = rownames(grouped_result),
        expected = c("1", "2")
      )
    })

    it("has the same columns and no rows without group_by", {
      ungrouped_result <- as.data.frame(
        taxonomy_grouping_summary(x, level = "genus")
      )

      expect_identical(
        object = ungrouped_result,
        expected = grouped_result[0, , drop = FALSE]
      )
    })
  })

  describe("print", {
    it("summarizes the grouping overall and by group", {
      expect_snapshot(print(taxonomy_grouping_summary(
        taxonomy_test_dataset(),
        level = "genus",
        group_by = "group"
      )))
    })

    it("summarizes only the overall grouping without group_by", {
      expect_snapshot(print(taxonomy_grouping_summary(
        taxonomy_test_dataset(),
        level = "genus"
      )))
    })
  })
})
