# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("group_overview", {
  it("returns one row per group, named by group label", {
    expect_identical(
      object = group_overview(statistics_test_dataset(), group_by = "group"),
      expected = data.frame(
        sample_count = c(2L, 2L),
        read_count = c(7, 7),
        # remember: group a, then z, even though s1 is in group z
        observed_feature_count = c(3L, 2L),
        absent_feature_count = c(1L, 2L),
        absence = c(0.25, 0.5),
        row.names = c("a", "z")
      )
    )
  })

  it("leaves the dimnames unnamed", {
    result <- group_overview(statistics_test_dataset(), group_by = "group")

    expect_null(object = names(dimnames(result)))
  })

  describe("group order", {
    it("follows factor level order and leaves out unused levels", {
      x <- statistics_test_dataset(
        groups = factor(
          c("z", "a", "z", "a"),
          levels = c("z", "unused", "a")
        )
      )

      expect_identical(
        object = rownames(group_overview(x, group_by = "group")),
        expected = c("z", "a")
      )
    })

    it("sorts numeric values as numbers", {
      x <- statistics_test_dataset(groups = c(10, 2, 10, 2))

      expect_identical(
        object = rownames(group_overview(x, group_by = "group")),
        expected = c("2", "10")
      )
    })
  })

  describe("when the grouping column has NA values", {
    it("errors, naming the column and the number of samples", {
      x <- statistics_test_dataset(groups = c("z", NA, "z", NA))

      expect_error(
        object = group_overview(x, group_by = "group"),
        regexp = "'group' is NA for 2 samples.*filter_samples",
        class = "micropraxis_argument_error"
      )
    })
  })

  describe("argument validation", {
    it("rejects a group_by that is not a single name", {
      expect_error(
        object = group_overview(
          statistics_test_dataset(),
          group_by = c("group", "group")
        ),
        regexp = "single sample data column name",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects a group_by that is not a sample data column", {
      expect_error(
        object = group_overview(statistics_test_dataset(), group_by = "site"),
        regexp = "not a column of the sample data: site",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects data that are not counts", {
      x <- micropraxis(
        counts = test_counts(),
        sample_data = test_sample_data()
      ) |>
        replace_zeros_constant(zero_replacement_value = 0.5) |>
        clr(log_base = 2)

      expect_error(
        object = group_overview(x, group_by = "group"),
        class = "micropraxis_state_error"
      )
    })

    it("rejects objects that are not datasets", {
      expect_error(
        object = group_overview(matrix(1:4, 2, 2), group_by = "group"),
        class = "micropraxis_dispatch_error"
      )
    })
  })
})
