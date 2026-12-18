# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("sample_statistics", {
  it("returns one row per sample, named by sample ID", {
    expect_identical(
      object = sample_statistics(statistics_test_dataset()),
      expected = data.frame(
        read_count = c(6, 2, 1, 5),
        feature_count = c(2L, 1L, 1L, 2L),
        sparsity = c(0.5, 0.75, 0.75, 0.5),
        row.names = c("s1", "s2", "s3", "s4")
      )
    )
  })

  it("leaves the dimnames unnamed", {
    result <- sample_statistics(statistics_test_dataset())

    expect_null(object = names(dimnames(result)))
  })

  it("measures sparsity against the features currently in the dataset", {
    x <- statistics_test_dataset() |>
      select_features(keep = c("f1", "f2", "f3"))

    expect_equal(
      object = sample_statistics(x)$sparsity,
      expected = c(1 / 3, 2 / 3, 2 / 3, 2 / 3)
    )
  })

  it("rejects data that are not counts", {
    expect_error(
      object = sample_statistics(test_dataset_clr()),
      class = "micropraxis_state_error"
    )
  })

  it("rejects objects that are not datasets", {
    expect_error(
      object = sample_statistics(matrix(1:4, 2, 2)),
      class = "micropraxis_dispatch_error"
    )
  })
})
