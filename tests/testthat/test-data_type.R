# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("data_type", {
  it("returns the data type of a dataset", {
    x <- micropraxis(
      counts = matrix(
        c(10.0, 1.0, 5.0, 3.0),
        nrow = 2,
        dimnames = list(c("sample_1", "sample_2"), c("asv_1", "asv_2"))
      )
    )

    expect_equal(object = data_type(x), expected = "counts")
  })

  it("throws a dispatch error on unsupported objects", {
    expect_error(data_type(123), class = "micropraxis_dispatch_error")
  })
})
