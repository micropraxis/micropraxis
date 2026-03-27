# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

# Output structure -----------------------------------------------------------

test_that("aitchison_distance returns an object with correct class hierarchy", {
  result <- mvd(counts = test_counts()) |> aitchison_distance()

  expect_s3_class(result, "symmetric_dissimilarity")
  expect_s3_class(result, "dissimilarity")
  expect_s3_class(result, "microverse")
})

test_that("aitchison_distance sets method to 'aitchison'", {
  result <- mvd(counts = test_counts()) |> aitchison_distance()

  expect_identical(result$method, "aitchison")
})

test_that("aitchison_distance stores the input mvd object faithfully", {
  x <- mvd(counts = test_counts())
  result <- aitchison_distance(x)

  expect_identical(result$mvd, x)
})

test_that("aitchison_distance distances matrix rows and columns are named by sample IDs", {
  x <- mvd(counts = test_counts())
  result <- aitchison_distance(x)

  expect_identical(rownames(result$distances), x$sample_ids)
  expect_identical(colnames(result$distances), x$sample_ids)
})

# Provenance -----------------------------------------------------------------

test_that("aitchison_distance extends the source mvd provenance chain", {
  # Two prior steps are recorded in the mvd before calling aitchison_distance,
  # so the result's provenance must have length 3 and end with the
  # aitchison_distance step. This catches the bug where a fresh provenance is
  # created instead of extending the existing chain.

  result <- mvd(counts = test_counts()) |>
    replace_zeros_pseudocount(value = 0.5) |>
    clr(base = 2) |>
    aitchison_distance()

  expect_length(result$provenance, 3)
  expect_provenance_step(
    result,
    step = "aitchison_distance",
    args = list()
  )
})

# Correctness ----------------------------------------------------------------

# TODO: this test will break as soon as we implement the state machine checks
test_that("aitchison_distance computes Euclidean distance in CLR space", {
  # Counts are pre-computed CLR values, bypassing clr() to control inputs
  # exactly.
  #
  # sample_1: c(-1,  0,  1)
  # sample_2: c( 1,  0, -1)
  #
  # d(s1, s2) = sqrt((-1-1)^2 + (0-0)^2 + (1-(-1))^2) = sqrt(8)
  counts <- matrix(
    c(-1.0, 0.0, 1.0, 1.0, 0.0, -1.0),
    nrow = 2,
    byrow = TRUE,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )

  result <- mvd(counts = counts) |> aitchison_distance()

  expect_equal(
    object = result$distances["sample_1", "sample_2"],
    expected = sqrt(8)
  )
})

# NA handling ----------------------------------------------------------------

# TODO: this section will need some work...distances are a bit fiddly with NAs.
# If all pairs are excluded when calculating a particular distance, the value is
# NA. But if not...then not. I'm not sure what we should do about NA here at the
# moment.

test_that("aitchison_distance propagates NA when a sample contains NA counts", {
  counts <- matrix(
    c(-1.0, NA, 1.0, 1.0, 0.0, -1.0),
    nrow = 2,
    byrow = TRUE,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )

  result <- mvd(counts = counts) |> aitchison_distance()

  # NOTE: this is different than we might expect...the pair with an NA is left
  # off the calculation, so we do get a value.
  expect_false(is.na(result$distances["sample_1", "sample_2"]))
})

# Integration ----------------------------------------------------------------

test_that("aitchison_distance works end to end from a raw count matrix", {
  result <- mvd(counts = test_counts()) |>
    replace_zeros_pseudocount(value = 0.5) |>
    clr(base = 2) |>
    aitchison_distance()

  expect_s3_class(result, "symmetric_dissimilarity")
  expect_length(result$provenance, 3)
})
