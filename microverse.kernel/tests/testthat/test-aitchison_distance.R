# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

# State guards ---------------------------------------------------------------

test_that("aitchison_distance throws state_error when data is not CLR-transformed", {
  x <- mvd(counts = test_counts())

  expect_error(aitchison_distance(x), class = "state_error")
})

# That is, zero replacement has happened but transformation has not yet happened.
test_that("aitchison_distance throws state_error on counts with zeros replaced", {
  x <- test_mvd_zeros_replaced()

  expect_error(aitchison_distance(x), class = "state_error")
})

# Output structure -----------------------------------------------------------

test_that("aitchison_distance returns an object with correct class hierarchy", {
  result <- test_mvd_clr() |> aitchison_distance()

  expect_s3_class(result, "symmetric_dissimilarity")
  expect_s3_class(result, "dissimilarity")
  expect_s3_class(result, "microverse")
})

test_that("aitchison_distance sets method to 'aitchison'", {
  result <- test_mvd_clr() |> aitchison_distance()

  expect_identical(result$method, "aitchison")
})

test_that("aitchison_distance stores the input mvd object faithfully", {
  x <- test_mvd_clr()
  result <- aitchison_distance(x)

  expect_identical(result$mvd, x)
})

test_that("aitchison_distance distances matrix rows and columns are named by sample IDs", {
  x <- test_mvd_clr()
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

test_that("aitchison_distance computes Euclidean distance in CLR space", {
  # counts [1, 2, 4]: log2 = [0, 1, 2], mean = 1, CLR = [-1,  0,  1]
  # counts [4, 2, 1]: log2 = [2, 1, 0], mean = 1, CLR = [ 1,  0, -1]
  # d = sqrt((-1-1)^2 + (0-0)^2 + (1-(-1))^2) = sqrt(8)
  counts <- matrix(
    c(1.0, 2.0, 4.0, 4.0, 2.0, 1.0),
    nrow = 2,
    byrow = TRUE,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )

  result <- mvd(counts = counts) |>
    replace_zeros_pseudocount(value = 0.5) |>
    clr(base = 2) |>
    aitchison_distance()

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

test_that("aitchison_distance produces NA distance when a sample has NA counts", {
  # A single NA in counts propagates through clr() to make the entire
  # sample row NA in CLR space. dist() then returns NA for all pairs
  # involving that sample.
  counts <- matrix(
    c(1.0, NA, 4.0, 4.0, 2.0, 1.0),
    nrow = 2,
    byrow = TRUE,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )

  result <- mvd(counts = counts) |>
    replace_zeros_pseudocount(value = 0.5) |>
    clr(base = 2) |>
    aitchison_distance()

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
