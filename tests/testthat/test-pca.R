# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("PCA", {
  describe("running on CLR-tranformed community estimates objects", {
    it("doesn't crash at least", {
      # TODO: actually fill out tests and check for correctness this one is
      # actually a good test for all the weird stuff that can happen in SVD when
      # your data is weird.
      #
      # expect_no_error({
      #   make_clr_community_estimates("dirichlet") |> pca()
      # })
    })
  })
})
