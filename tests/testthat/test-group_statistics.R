# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("group_statistics", {
  it("has one row per group and metric, in group then metric order", {
    result <- group_statistics(statistics_test_dataset(), group_by = "group")

    expect_identical(
      object = names(result),
      expected = c(
        "group",
        "metric",
        "minimum",
        "first_quartile",
        "median",
        "mean",
        "third_quartile",
        "maximum",
        "standard_deviation"
      )
    )
    expect_identical(
      object = result$group,
      expected = rep(c("a", "z"), each = 4)
    )
    expect_identical(
      object = result$metric,
      expected = rep(
        c("read_count", "feature_count", "sparsity", "observed_sparsity"),
        times = 2
      )
    )
    expect_identical(object = rownames(result), expected = as.character(1:8))
  })

  it("summarizes each metric across the samples of the group", {
    result <- group_statistics(statistics_test_dataset(), group_by = "group")

    # Group "a" has samples with 2 and 5 reads; group "z" has 6 and 1.
    expect_equal(
      object = result[result$metric == "read_count", -(1:2)],
      expected = data.frame(
        minimum = c(2, 1),
        first_quartile = c(2.75, 2.25),
        median = c(3.5, 3.5),
        mean = c(3.5, 3.5),
        third_quartile = c(4.25, 4.75),
        maximum = c(5, 6),
        standard_deviation = c(sqrt(4.5), sqrt(12.5)),
        row.names = c(1L, 5L)
      )
    )
  })

  it("measures observed_sparsity against the features observed in the group", {
    result <- group_statistics(statistics_test_dataset(), group_by = "group")

    # Group "a" observes f2, f3, f4: s2 is zero for 2 of them, s4 for 1.
    # Group "z" observes f1, f3: s1 is zero for neither, s3 for 1.
    expect_equal(
      object = result$mean[result$metric == "observed_sparsity"],
      expected = c(mean(c(2 / 3, 1 / 3)), mean(c(0, 1 / 2)))
    )
  })

  it("agrees with the pooled zero fraction and the group totals", {
    x <- statistics_test_dataset()
    result <- group_statistics(x, group_by = "group")
    overview <- group_overview(x, group_by = "group")

    # Each group has 2 samples x 4 features = 8 cells; "a" and "z" each have 5
    # zeros.
    expect_equal(
      object = result$mean[result$metric == "sparsity"],
      expected = c(5 / 8, 5 / 8)
    )
    expect_equal(
      object = result$mean[result$metric == "read_count"] *
        overview$sample_count,
      expected = overview$read_count
    )
  })

  it("gives an NA standard deviation for a single-sample group", {
    x <- statistics_test_dataset(groups = c("only", "other", "other", "other"))
    result <- group_statistics(x, group_by = "group")

    expect_identical(
      object = result$standard_deviation[result$group == "only"],
      expected = rep(NA_real_, 4)
    )
  })

  it("errors when the grouping column has NA values", {
    x <- statistics_test_dataset(groups = c("z", "a", NA, "a"))

    expect_error(
      object = group_statistics(x, group_by = "group"),
      regexp = "'group' is NA for 1 sample\\.",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects a group_by that is not a sample data column", {
    expect_error(
      object = group_statistics(statistics_test_dataset(), group_by = "site"),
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
      object = group_statistics(x, group_by = "group"),
      class = "micropraxis_state_error"
    )
  })

  it("rejects objects that are not datasets", {
    expect_error(
      object = group_statistics(matrix(1:4, 2, 2), group_by = "group"),
      class = "micropraxis_dispatch_error"
    )
  })
})
