# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# State guards ---------------------------------------------------------------

test_that("shannon throws state_error when data is CLR-transformed", {
  x <- test_mpd_clr()

  expect_error(shannon(x, base = 2), class = "micropraxis_state_error")
})

# Output structure -----------------------------------------------------------

test_that("shannon returns an object with correct class hierarchy", {
  result <- micropraxis(counts = test_counts()) |> shannon(base = 2)

  expect_s3_class(result, "micropraxis_alpha")
  expect_s3_class(result, "micropraxis")
})

test_that("shannon sets method to 'shannon'", {
  result <- micropraxis(counts = test_counts()) |> shannon(base = 2)

  expect_identical(result$method, "shannon")
})

test_that("shannon stores the input mpd object faithfully", {
  x <- micropraxis(counts = test_counts())
  result <- shannon(x, base = 2)

  expect_identical(result$mpd, x)
})

test_that("shannon values are named with sample IDs", {
  x <- micropraxis(counts = test_counts())
  result <- shannon(x, base = 2)

  expect_identical(names(result$values), x$sample_ids)
})

# Provenance -----------------------------------------------------------------

test_that("shannon extends the source mpd provenance chain", {
  # One prior step is recorded in the mpd before calling shannon,
  # so the result's provenance must have length 2 and end with the
  # shannon step. This catches the bug where a fresh provenance is
  # created instead of extending the existing chain.

  result <- micropraxis(counts = test_counts()) |>
    replace_zeros_pseudocount(value = 0.5) |>
    shannon(base = 2)

  expect_length(result$provenance, 2)
  expect_provenance_step(result, step = "shannon", args = list(base = 2))
})

# Correctness ----------------------------------------------------------------

test_that("shannon computes entropy correctly (base 2)", {
  # sample_1: counts [2, 2, 0] -> proportions [0.5, 0.5] -> H = 1 bit
  # sample_2: counts [4, 2, 2] -> proportions [0.5, 0.25, 0.25] -> H = 1.5 bits
  counts <- matrix(
    c(
      # sample_1
      2.0,
      2.0,
      0.0,
      # sample_2
      4.0,
      2.0,
      2.0
    ),
    byrow = TRUE,
    nrow = 2,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )

  result <- micropraxis(counts = counts) |> shannon(base = 2)

  expect_equal(object = result$values[["sample_1"]], expected = 1)
  expect_equal(object = result$values[["sample_2"]], expected = 1.5)
})

test_that("shannon excludes zeros from entropy calculation", {
  # sample with one non-zero count has H = 0 regardless of zero counts
  counts <- matrix(
    c(4.0, 0.0, 0.0),
    nrow = 1,
    dimnames = list("sample_1", c("asv_1", "asv_2", "asv_3"))
  )

  result <- micropraxis(counts = counts) |> shannon(base = 2)

  expect_equal(object = result$values[["sample_1"]], expected = 0)
})

test_that("shannon works on relative_abundance data_type", {
  # Verify the state guard permits relative_abundance input.
  # Proportions that sum to 1: [0.5, 0.25, 0.25] -> H = 1.5 bits
  counts <- matrix(
    c(0.5, 0.25, 0.25),
    nrow = 1,
    dimnames = list("sample_1", c("asv_1", "asv_2", "asv_3"))
  )

  x <- micropraxis(counts = counts)
  # TODO: this is sort of a dirty hack, because we don't actually have a
  # relative abundance function at the moment. But we also don't really let the
  # user provide relative abundance data. This will need to be changed
  # eventually.
  x$state$data_type <- "proportions"

  result <- shannon(x, base = 2)

  expect_equal(object = result$values[["sample_1"]], expected = 1.5)
})

# NA handling ----------------------------------------------------------------

test_that("shannon fails if user has messed up the mpd object", {
  counts <- matrix(
    c(2.0, 2.0, 2.0),
    nrow = 1,
    dimnames = list("sample_1", c("asv_1", "asv_2", "asv_3"))
  )

  x <- micropraxis(counts)
  # User does something naughty
  x$counts[1, 2] <- NA

  # Shannon errors out because we have invalidated the mpd object
  expect_error(shannon(x, base = 2), class = "micropraxis_assertion_error")
})
