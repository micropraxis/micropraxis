# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

make_distances <- function() {
  matrix(
    # fmt: skip
    c(
      0, 1, 2,
      1, 0, 3,
      2, 3, 0
    ),
    nrow = 3,
    byrow = TRUE,
    dimnames = list(
      c("sample_1", "sample_2", "sample_3"),
      c("sample_1", "sample_2", "sample_3")
    )
  )
}

make_dissimilarity <- function() {
  new_dissimilarity(
    values = make_distances(),
    method = "aitchison",
    provenance = new_provenance()
  )
}

make_quantified_dissimilarity <- function() {
  new_quantified_dissimilarity(
    values = make_distances(),
    variances = make_distances() / 10,
    method = "aitchison",
    provenance = new_provenance()
  )
}

describe("validating dissimilarity fields", {
  it("accepts a well-formed dissimilarity", {
    expect_no_error(validate_dissimilarity(make_dissimilarity()))
  })

  it("rejects an object that is not a dissimilarity", {
    x <- make_dissimilarity()
    class(x) <- c("micropraxis_alpha", "micropraxis")

    expect_error(
      validate_dissimilarity(x),
      regexp = "x must be a micropraxis_dissimilarity object",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects provenance that is a plain list", {
    x <- make_dissimilarity()
    attr(x, "micropraxis_provenance") <- list()

    expect_error(
      validate_dissimilarity(x),
      regexp = "provenance must be a micropraxis_provenance object",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects values containing NA", {
    x <- make_dissimilarity()
    x$values[1, 2] <- NA
    x$values[2, 1] <- NA

    expect_error(
      validate_dissimilarity(x),
      regexp = "values must contain only finite values",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects negative values", {
    x <- make_dissimilarity()
    x$values[1, 2] <- -1
    x$values[2, 1] <- -1

    expect_error(
      validate_dissimilarity(x),
      regexp = "values must be non-negative",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects values without sample IDs as row names", {
    x <- make_dissimilarity()
    dimnames(x$values) <- NULL

    expect_error(
      validate_dissimilarity(x),
      regexp = "rownames\\(values\\) must be a non-NA character vector",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects duplicate sample IDs", {
    x <- make_dissimilarity()
    ids <- c("sample_1", "sample_1", "sample_3")
    dimnames(x$values) <- list(ids, ids)

    expect_error(
      validate_dissimilarity(x),
      regexp = "rownames\\(values\\) must be unique",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects column names that differ from the row names", {
    x <- make_dissimilarity()
    colnames(x$values) <- c("sample_3", "sample_2", "sample_1")

    expect_error(
      validate_dissimilarity(x),
      regexp = "colnames\\(values\\) must be identical to rownames\\(values\\)",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects values that are not symmetric", {
    x <- make_dissimilarity()
    x$values[1, 2] <- 5

    expect_error(
      validate_dissimilarity(x),
      regexp = "values must be symmetric",
      class = "micropraxis_argument_error"
    )
  })
})

describe("validating quantified dissimilarity fields", {
  it("accepts a well-formed quantified dissimilarity", {
    expect_no_error(
      validate_quantified_dissimilarity(make_quantified_dissimilarity())
    )
  })

  it("rejects a dissimilarity without variances", {
    expect_error(
      validate_quantified_dissimilarity(make_dissimilarity()),
      regexp = "x must be a micropraxis_quantified_dissimilarity object",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects variances containing NA", {
    x <- make_quantified_dissimilarity()
    x$variances[1, 2] <- NA
    x$variances[2, 1] <- NA

    expect_error(
      validate_quantified_dissimilarity(x),
      regexp = "variances must contain only finite values",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects negative variances", {
    x <- make_quantified_dissimilarity()
    x$variances[1, 2] <- -1

    expect_error(
      validate_quantified_dissimilarity(x),
      regexp = "variances must be non-negative",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects variances whose samples differ from the values", {
    x <- make_quantified_dissimilarity()
    ids <- c("sample_3", "sample_2", "sample_1")
    dimnames(x$variances) <- list(ids, ids)

    expect_error(
      validate_quantified_dissimilarity(x),
      regexp = "variances must have the same dimnames as values",
      class = "micropraxis_argument_error"
    )
  })
})
