# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Create count data for tests (3 features, 2 samples)
#
test_counts <- function() {
  matrix(
    # Force double storage, as that's what we use internally.
    c(10.0, 0.0, 5.0, 3.0, 8.0, 1.0),
    nrow = 2,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )
}

# Create sample_data for tests (2 samples, 1 grouping variable)
#
test_sample_data <- function() {
  data.frame(
    sample = c("sample_1", "sample_2"),
    group = c("control", "treatment"),
    row.names = c("sample_1", "sample_2")
  )
}

test_taxonomy_data <- function() {
  data.frame(
    Phylum = c("phylum_1", "phylum_1", "phylum_2"),
    Genus = c("genus_1", "genus_2", "genus_3"),
    row.names = c("asv_1", "asv_2", "asv_3")
  )
}

# Create an mpd in counts state with zeros absent.
# Used as a starting point for tests that require this precondition.
#
# Technically, this is Zero Replaced data, not data with no zeros naturally.
test_mpd_zeros_absent <- function() {
  micropraxis(counts = test_counts()) |>
    replace_zeros_pseudocount(value = 0.5)
}

# Create an mpd in CLR state.
# Used as a starting point for tests that require CLR-transformed data.
#
test_mpd_clr <- function() {
  micropraxis(counts = test_counts()) |>
    replace_zeros_pseudocount(value = 0.5) |>
    clr(base = 2)
}
