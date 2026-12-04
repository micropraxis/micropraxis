# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

make_alpha <- function() {
  new_alpha(
    values = c(sample_1 = 1.2, sample_2 = 0.8),
    method = "shannon",
    provenance = new_provenance()
  )
}

make_quantified_alpha <- function() {
  new_quantified_alpha(
    values = c(sample_1 = 1.2, sample_2 = 0.8),
    variances = c(sample_1 = 0.01, sample_2 = 0.02),
    method = "shannon",
    provenance = new_provenance()
  )
}

describe("validating alpha fields", {
  it("accepts a well-formed alpha", {
    expect_no_error(validate_alpha(make_alpha()))
  })

  it("rejects an object that is not an alpha", {
    x <- make_alpha()
    class(x) <- c("micropraxis_dissimilarity", "micropraxis")

    expect_error(
      validate_alpha(x),
      regexp = "x must be a micropraxis_alpha object",
      class = "micropraxis_argument_error"
    )
  })

  # A plain list has the right shape but none of the provenance methods, such
  # as print() and read_provenance().
  it("rejects provenance that is a plain list", {
    x <- make_alpha()
    attr(x, "micropraxis_provenance") <- list()

    expect_error(
      validate_alpha(x),
      regexp = "provenance must be a micropraxis_provenance object",
      class = "micropraxis_argument_error"
    )
  })
})

describe("validating quantified alpha fields", {
  it("accepts a well-formed quantified alpha", {
    expect_no_error(validate_quantified_alpha(make_quantified_alpha()))
  })

  it("rejects an alpha without variances", {
    expect_error(
      validate_quantified_alpha(make_alpha()),
      regexp = "x must be a micropraxis_quantified_alpha object",
      class = "micropraxis_argument_error"
    )
  })
})

describe("as.data.frame for alpha diversity", {
  describe("for alpha diversity", {
    it("has one row per sample with its ID, method, and value", {
      expect_identical(
        object = as.data.frame(make_alpha()),
        expected = data.frame(
          sample_id = c("sample_1", "sample_2"),
          method = c("shannon", "shannon"),
          value = c(1.2, 0.8)
        )
      )
    })

    it("uses the given row names", {
      expect_identical(
        object = rownames(as.data.frame(make_alpha(), row.names = c("a", "b"))),
        expected = c("a", "b")
      )
    })
  })

  describe("for quantified alpha diversity", {
    it("adds each sample's variance", {
      expect_identical(
        object = as.data.frame(make_quantified_alpha()),
        expected = data.frame(
          sample_id = c("sample_1", "sample_2"),
          method = c("shannon", "shannon"),
          value = c(1.2, 0.8),
          variance = c(0.01, 0.02)
        )
      )
    })

    it("uses the given row names", {
      expect_identical(
        object = rownames(
          as.data.frame(make_quantified_alpha(), row.names = c("a", "b"))
        ),
        expected = c("a", "b")
      )
    })
  })
})
