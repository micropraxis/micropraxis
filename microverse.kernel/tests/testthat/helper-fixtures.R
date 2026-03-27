# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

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

# Create metadata for tests (2 samples, 1 grouping variable)
#
test_metadata <- function() {
  data.frame(
    sample = c("sample_1", "sample_2"),
    group = c("control", "treatment"),
    row.names = c("sample_1", "sample_2")
  )
}

# Create an mvd in counts state with zeros replaced.
# Used as a starting point for tests that require this precondition.
#
test_mvd_zeros_replaced <- function() {
  mvd(counts = test_counts()) |>
    replace_zeros_pseudocount(value = 0.5)
}

# Create an mvd in CLR state.
# Used as a starting point for tests that require CLR-transformed data.
#
test_mvd_clr <- function() {
  mvd(counts = test_counts()) |>
    replace_zeros_pseudocount(value = 0.5) |>
    clr(base = 2)
}
