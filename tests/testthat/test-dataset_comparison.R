# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# See statistics_test_dataset() for the toy table. With the default groups,
# group "a" is s2 and s4, and group "z" is s1 and s3.

describe("dataset_comparison", {
  describe("result structure", {
    x <- statistics_test_dataset()
    result <- dataset_comparison(x, x, group_by = "group")

    it("is a micropraxis_dataset_comparison with the documented fields", {
      expect_identical(
        object = class(result),
        expected = c("micropraxis_dataset_comparison", "micropraxis")
      )
      expect_identical(
        object = names(result),
        expected = c(
          "overall",
          "groups",
          "removed_sample_ids",
          "removed_feature_ids"
        )
      )
    })

    it("has no provenance", {
      expect_error(
        object = provenance(result),
        class = "micropraxis_dispatch_error"
      )
    })
  })

  describe("after a feature filter whose cascade empties a sample", {
    # Keeping f1 and f3 leaves s2 empty, so it is dropped too.
    x <- statistics_test_dataset()
    filtered <- filter_features(x, where = c(TRUE, FALSE, TRUE, FALSE))
    result <- dataset_comparison(x, filtered, group_by = "group")

    it("reports the overall counts before and after", {
      expect_identical(
        object = result$overall,
        expected = data.frame(
          sample_count_before = 4L,
          sample_count_after = 3L,
          feature_count_before = 4L,
          feature_count_after = 2L,
          read_count_before = 14,
          read_count_after = 11
        )
      )
    })

    it("reports each group, counting the removed features it observed", {
      expect_identical(
        object = result$groups,
        expected = data.frame(
          sample_count_before = c(2L, 2L),
          # s2 dropped
          sample_count_after = c(1L, 2L),
          read_count_before = c(7, 7),
          read_count_after = c(4, 7),
          observed_feature_count_before = c(3L, 2L),
          observed_feature_count_after = c(1L, 2L),
          removed_feature_count = c(2L, 0L),
          no_longer_observed_feature_count = c(0L, 0L),
          lost_feature_fraction = c(2 / 3, 0),
          row.names = c("a", "z")
        )
      )
    })

    it("lists the removed sample and feature IDs, including the cascade", {
      expect_identical(object = result$removed_sample_ids, expected = "s2")
      expect_identical(
        object = result$removed_feature_ids,
        expected = c("f2", "f4")
      )
    })
  })

  describe("after a sample filter", {
    # Removing s1 keeps every feature, but group "z" no longer observes f3,
    # which only s1 had in that group.
    x <- statistics_test_dataset()
    filtered <- select_samples(x, keep = c("s2", "s3", "s4"))
    result <- dataset_comparison(x, filtered, group_by = "group")

    it("counts features still in the dataset but no longer in the group", {
      expect_identical(
        object = result$groups["z", , drop = FALSE],
        expected = data.frame(
          sample_count_before = 2L,
          sample_count_after = 1L,
          read_count_before = 7,
          read_count_after = 1,
          observed_feature_count_before = 2L,
          observed_feature_count_after = 1L,
          removed_feature_count = 0L,
          no_longer_observed_feature_count = 1L,
          lost_feature_fraction = 1 / 2,
          row.names = "z"
        )
      )
    })

    it("removes no features", {
      expect_identical(object = result$removed_sample_ids, expected = "s1")
      expect_identical(
        object = result$removed_feature_ids,
        expected = character(0)
      )
    })
  })

  describe("when a group loses all of its samples", {
    # Keeping s1 and s3 empties group "a" and leaves f2 and f4 empty.
    x <- statistics_test_dataset()
    filtered <- select_samples(x, keep = c("s1", "s3"))
    result <- dataset_comparison(x, filtered, group_by = "group")

    it("still reports the group, with no samples after", {
      expect_identical(
        object = result$groups["a", , drop = FALSE],
        expected = data.frame(
          sample_count_before = 2L,
          sample_count_after = 0L,
          read_count_before = 7,
          read_count_after = 0,
          observed_feature_count_before = 3L,
          observed_feature_count_after = 0L,
          removed_feature_count = 2L,
          no_longer_observed_feature_count = 1L,
          lost_feature_fraction = 1,
          row.names = "a"
        )
      )
    })
  })

  describe("across a chain of steps", {
    # Removing s1 leaves s2 with only f2; removing f2 then empties s2.
    x <- statistics_test_dataset()
    filtered <- x |>
      select_samples(keep = c("s2", "s3", "s4")) |>
      select_features(keep = c("f1", "f3", "f4"))
    result <- dataset_comparison(x, filtered, group_by = "group")

    it("reports the cumulative change", {
      expect_identical(
        object = result$removed_sample_ids,
        expected = c("s1", "s2")
      )
      expect_identical(object = result$removed_feature_ids, expected = "f2")
      expect_identical(
        object = result$groups$removed_feature_count,
        expected = c(1L, 0L)
      )
      expect_identical(
        object = result$groups$no_longer_observed_feature_count,
        expected = c(0L, 1L)
      )
    })
  })

  describe("when a dataset is compared with itself", {
    x <- statistics_test_dataset()
    result <- dataset_comparison(x, x, group_by = "group")

    it("reports no change", {
      expect_identical(
        object = result$groups$sample_count_after,
        expected = result$groups$sample_count_before
      )
      expect_identical(
        object = result$groups$lost_feature_fraction,
        expected = c(0, 0)
      )
      expect_identical(
        object = result$removed_sample_ids,
        expected = character(0)
      )
      expect_identical(
        object = result$removed_feature_ids,
        expected = character(0)
      )
    })
  })

  describe("without group_by", {
    x <- statistics_test_dataset()
    filtered <- filter_features(x, where = c(TRUE, FALSE, TRUE, FALSE))
    result <- dataset_comparison(x, filtered)

    it("reports the overall change and the removed IDs", {
      expect_identical(
        object = result$overall,
        expected = dataset_comparison(x, filtered, group_by = "group")$overall
      )
      expect_identical(object = result$removed_sample_ids, expected = "s2")
      expect_identical(
        object = result$removed_feature_ids,
        expected = c("f2", "f4")
      )
    })

    it("has no group table", {
      expect_null(object = result$groups)
    })

    it("works on datasets without sample data", {
      bare <- micropraxis(counts = x$counts)
      bare_filtered <- select_samples(bare, keep = c("s1", "s4"))

      expect_identical(
        object = dataset_comparison(bare, bare_filtered)$removed_sample_ids,
        expected = c("s2", "s3")
      )
    })
  })

  describe("validation", {
    x <- statistics_test_dataset()

    it("rejects an after that is not a subset of before", {
      unrelated <- micropraxis(
        counts = test_counts(),
        sample_data = test_sample_data()
      )

      expect_error(
        object = dataset_comparison(x, unrelated, group_by = "group"),
        regexp = "not a subset.*samples that `before` doesn't: sample_1",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects before and after the wrong way round", {
      filtered <- select_samples(x, keep = c("s1", "s2", "s4"))

      expect_error(
        object = dataset_comparison(filtered, x, group_by = "group"),
        regexp = "swap",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects an after whose features were grouped by taxonomy", {
      with_taxonomy <- micropraxis(
        counts = x$counts,
        sample_data = x$sample_data,
        taxonomy = data.frame(
          phylum = c("p1", "p1", "p2", "p2"),
          row.names = colnames(x$counts)
        )
      )
      grouped <- group_features_by_taxonomy(with_taxonomy, level = "phylum")

      expect_error(
        object = dataset_comparison(with_taxonomy, grouped, group_by = "group"),
        regexp = "group_features_by_taxonomy",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects an after whose counts were changed", {
      replaced <- replace_zeros_constant(x, zero_replacement_value = 0.5)

      expect_error(
        object = dataset_comparison(x, replaced, group_by = "group"),
        regexp = "counts of `after` differ",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects data that are not counts", {
      transformed <- x |>
        replace_zeros_constant(zero_replacement_value = 0.5) |>
        clr(log_base = 2)

      expect_error(
        object = dataset_comparison(x, transformed, group_by = "group"),
        regexp = "`after` does not hold counts.*before their values",
        class = "micropraxis_state_error"
      )
    })

    it("rejects NA values in the grouping column", {
      with_missing <- statistics_test_dataset(groups = c("z", NA, "z", "a"))

      expect_error(
        object = dataset_comparison(
          with_missing,
          with_missing,
          group_by = "group"
        ),
        regexp = "is NA for 1 sample",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects grouping values that differ between before and after", {
      regrouped <- x
      regrouped$sample_data$group[[1]] <- "a"

      expect_error(
        object = dataset_comparison(x, regrouped, group_by = "group"),
        regexp = "'group' of `after` differs",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects an after that is not a dataset", {
      expect_error(
        object = dataset_comparison(x, x$counts, group_by = "group"),
        regexp = "`after` must be a micropraxis dataset",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects a before that is not a dataset", {
      expect_error(
        object = dataset_comparison(x$counts, x, group_by = "group"),
        class = "micropraxis_dispatch_error"
      )
    })
  })

  describe("as.data.frame", {
    x <- statistics_test_dataset()
    filtered <- filter_features(x, where = c(TRUE, FALSE, TRUE, FALSE))
    result <- as.data.frame(dataset_comparison(x, filtered, group_by = "group"))

    it("puts the group labels in a column before the group table's columns", {
      expect_identical(
        object = names(result),
        expected = c(
          "group",
          "sample_count_before",
          "sample_count_after",
          "read_count_before",
          "read_count_after",
          "observed_feature_count_before",
          "observed_feature_count_after",
          "removed_feature_count",
          "no_longer_observed_feature_count",
          "lost_feature_fraction"
        )
      )
      expect_identical(object = result$group, expected = c("a", "z"))
    })

    it("leaves the row names unset", {
      expect_identical(object = rownames(result), expected = c("1", "2"))
    })

    it("has the same columns and no rows without group_by", {
      ungrouped <- as.data.frame(dataset_comparison(x, filtered))

      expect_identical(object = ungrouped, expected = result[0, , drop = FALSE])
    })
  })

  describe("print", {
    it("summarizes the change overall and by group", {
      x <- statistics_test_dataset()
      filtered <- filter_features(x, where = c(TRUE, FALSE, TRUE, FALSE))

      expect_snapshot(print(dataset_comparison(
        x,
        filtered,
        group_by = "group"
      )))
    })

    it("summarizes only the overall change without group_by", {
      x <- statistics_test_dataset()
      filtered <- filter_features(x, where = c(TRUE, FALSE, TRUE, FALSE))

      expect_snapshot(print(dataset_comparison(x, filtered)))
    })
  })
})
