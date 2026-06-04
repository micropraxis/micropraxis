# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("aitchison distance", {
  describe("handling good and bad state", {
    it("throws assertion error if data is not a community estimates object", {
      x <- test_mpd_clr()
      expect_error(
        aitchison_distance(x),
        class = "micropraxis_dispatch_error",
        regex = "not defined"
      )
    })

    it("throws state_error if data is not CLR-transformed")
    it("throws if the input is bad")
  })

  describe("return value output structure", {
    it("returns an object with correct class hierarchy")
    it("sets method to aitchison")
    it("names distances matrix rows and columns are named by sample IDs")
  })

  describe("provenance tracking", {
    it("extends the provenance chain")
  })

  describe("correctness", {
    it("computes the correct aitchison distance matrix")
  })

  describe("integration testing", {})
})
