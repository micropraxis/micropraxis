# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("kernelfun", {
  it("throws a dispatch error when the kernel name is not a character", {
    expect_error(kernelfun(123), class = "micropraxis_dispatch_error")
  })
})
