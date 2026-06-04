# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

`%||%` <- function(x, y) if (is.null(x)) y else x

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

default_state <- function(
  data_type = NULL,
  winsorized = NULL,
  user_replaced_zeros = NULL,
  grouped_by = NULL,
  features_grouped_by_taxonomy_level = NULL
) {
  new_state(
    data_type = data_type,
    winsorized = winsorized,
    user_replaced_zeros = user_replaced_zeros,
    grouped_by = grouped_by,
    features_grouped_by_taxonomy_level = features_grouped_by_taxonomy_level
  )
}

default_mpd <- function(
  counts = NULL,
  sample_data = NULL,
  taxonomy = NULL,
  sample_ids = NULL,
  feature_ids = NULL,
  state = NULL,
  provenance = NULL
) {
  new_mpd(
    counts = NULL,
    sample_data = NULL,
    taxonomy = NULL,
    sample_ids = NULL,
    feature_ids = NULL,
    state = state %||% default_state(),
    provenance = NULL
  )
}
