# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("feature_statistics", {
  it("returns one row per feature, named by feature ID", {
    expect_identical(
      object = feature_statistics(statistics_test_dataset()),
      expected = data.frame(
        read_count = c(6, 2, 5, 1),
        sample_count = c(2L, 1L, 2L, 1L),
        sparsity = c(0.5, 0.75, 0.5, 0.75),
        row.names = c("f1", "f2", "f3", "f4")
      )
    )
  })

  it("leaves the dimnames unnamed", {
    result <- feature_statistics(statistics_test_dataset())

    expect_null(object = names(dimnames(result)))
  })

  it("measures sparsity against the samples currently in the dataset", {
    x <- statistics_test_dataset() |>
      select_samples(keep = c("s1", "s2", "s4"))

    expect_equal(
      object = feature_statistics(x)$sparsity,
      expected = c(2 / 3, 2 / 3, 1 / 3, 2 / 3)
    )
  })

  it("rejects data that are not counts", {
    expect_error(
      object = feature_statistics(test_dataset_clr()),
      class = "micropraxis_state_error"
    )
  })

  it("rejects objects that are not datasets", {
    expect_error(
      object = feature_statistics(matrix(1:4, 2, 2)),
      class = "micropraxis_dispatch_error"
    )
  })
})
