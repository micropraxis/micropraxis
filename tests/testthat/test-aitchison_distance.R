# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# State guards ---------------------------------------------------------------

test_that("aitchison_distance throws state_error when data is not CLR-transformed", {
  # x <- micropraxis(counts = test_counts())
  # expect_error(aitchison_distance(x), class = "micropraxis_state_error")
})

# TODO: I don't think we actually need this test
# That is, zero replacement has happened but transformation has not yet happened.
test_that("aitchison_distance throws state_error on counts with zeros replaced", {
  # x <- test_mpd_zeros_absent()
  # expect_error(aitchison_distance(x), class = "micropraxis_state_error")
})

# Output structure -----------------------------------------------------------

test_that("aitchison_distance returns an object with correct class hierarchy", {
  # result <- test_mpd_clr() |> aitchison_distance()
  # expect_s3_class(result, "micropraxis_symmetric_dissimilarity")
  # expect_s3_class(result, "micropraxis_dissimilarity")
  # expect_s3_class(result, "micropraxis")
})

test_that("aitchison_distance sets method to 'aitchison'", {
  # result <- test_mpd_clr() |> aitchison_distance()
  # expect_identical(result$method, "aitchison")
})

test_that("aitchison_distance stores the input mpd object faithfully", {
  # x <- test_mpd_clr()
  # result <- aitchison_distance(x)
  # expect_identical(result$mpd, x)
})

test_that("aitchison_distance distances matrix rows and columns are named by sample IDs", {
  # x <- test_mpd_clr()
  # result <- aitchison_distance(x)
  # expect_identical(rownames(result$distances), x$sample_ids)
  # expect_identical(colnames(result$distances), x$sample_ids)
})

# Provenance -----------------------------------------------------------------

test_that("aitchison_distance extends the source mpd provenance chain", {
  # Two prior steps are recorded in the mpd before calling aitchison_distance,
  # so the result's provenance must have length 3 and end with the
  # aitchison_distance step. This catches the bug where a fresh provenance is
  # created instead of extending the existing chain.
  # result <- micropraxis(counts = test_counts()) |>
  #   replace_zeros_pseudocount(value = 0.5) |>
  #   clr(base = 2) |>
  #   aitchison_distance()
  # expect_length(result$provenance, 3)
  # expect_provenance_step(
  #   result,
  #   step = "aitchison_distance",
  #   args = list()
  # )
})

# Correctness ----------------------------------------------------------------

test_that("aitchison_distance computes Euclidean distance in CLR space", {
  # counts [1, 2, 4]: log2 = [0, 1, 2], mean = 1, CLR = [-1,  0,  1]
  # counts [4, 2, 1]: log2 = [2, 1, 0], mean = 1, CLR = [ 1,  0, -1]
  # d = sqrt((-1-1)^2 + (0-0)^2 + (1-(-1))^2) = sqrt(8)
  # counts <- matrix(
  #   c(1.0, 2.0, 4.0, 4.0, 2.0, 1.0),
  #   nrow = 2,
  #   byrow = TRUE,
  #   dimnames = list(
  #     c("sample_1", "sample_2"),
  #     c("asv_1", "asv_2", "asv_3")
  #   )
  # )
  # result <- micropraxis(counts = counts) |>
  #   clr(base = 2) |>
  #   aitchison_distance()
  # expect_equal(
  #   object = result$distances["sample_1", "sample_2"],
  #   expected = sqrt(8)
  # )
})


# Integration ----------------------------------------------------------------

test_that("aitchison_distance works end to end from a raw count matrix", {
  # result <- micropraxis(counts = test_counts()) |>
  #   replace_zeros_pseudocount(value = 0.5) |>
  #   clr(base = 2) |>
  #   aitchison_distance()
  # expect_s3_class(result, "micropraxis_symmetric_dissimilarity")
  # expect_length(result$provenance, 3)
})

# Error on bad input ---------------------------------------------------------

test_that("aitchison_distance throws if the input is bad", {
  # x <- micropraxis(counts = test_counts()) |>
  #   replace_zeros_pseudocount(value = 1) |>
  #   clr(base = 2)
  # # User messes with the internal table data
  # x$counts[1, 1] <- NA
  # # And we get an error!
  # expect_error(aitchison_distance(x), class = "micropraxis_assertion_error")
})
