# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("proportion_explained", {
  it("returns the proportion_explained field of a PCA result", {
    result <- test_dataset_clr() |> pca()

    expect_identical(
      object = proportion_explained(result),
      expected = result$proportion_explained
    )
  })

  it("reports a dispatch error for unsupported objects", {
    expect_error(
      proportion_explained(list()),
      regexp = "proportion_explained.*list",
      class = "micropraxis_dispatch_error"
    )
  })
})
