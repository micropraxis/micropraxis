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

# Create a dataset in counts state with zeros absent.
# Used as a starting point for tests that require this precondition.
#
# Technically, this is Zero Replaced data, not data with no zeros naturally.
test_dataset_zeros_absent <- function() {
  micropraxis(counts = test_counts()) |>
    replace_zeros_constant(zero_replacement_value = 0.5)
}

# Create a dataset in CLR state.
# Used as a starting point for tests that require CLR-transformed data.
#
test_dataset_clr <- function() {
  micropraxis(counts = test_counts()) |>
    replace_zeros_constant(zero_replacement_value = 0.5) |>
    clr(log_base = 2)
}

# Fit DivNet community estimates with as few iterations as the fitter allows.
# The estimates themselves are meaningless; use this only when a test needs a
# real divnet_community_estimates object (e.g., for dispatch or shape checks)
# rather than particular estimated values.
test_divnet_community_estimates <- function(x, covariates) {
  suppressMessages(divnet_community_estimates(
    x,
    covariates = covariates,
    base_feature_index = 1,
    expectation_maximization_iterations = 4,
    monte_carlo_iterations = 4,
    step_size = 0.01,
    zero_replacement_value = 0.5,
    bootstrap_count = 2
  ))
}

default_state <- function(
  data_type = NULL,
  log_base = NULL,
  winsorized = NULL,
  user_replaced_zeros = NULL,
  grouped_by = NULL,
  features_grouped_by_taxonomy_level = NULL
) {
  new_state(
    data_type = data_type,
    log_base = log_base,
    winsorized = winsorized,
    user_replaced_zeros = user_replaced_zeros,
    grouped_by = grouped_by,
    features_grouped_by_taxonomy_level = features_grouped_by_taxonomy_level
  )
}

default_dataset <- function(
  counts = NULL,
  sample_data = NULL,
  taxonomy = NULL,
  sample_ids = NULL,
  feature_ids = NULL,
  state = NULL,
  provenance = NULL
) {
  new_dataset(
    counts = NULL,
    sample_data = NULL,
    taxonomy = NULL,
    sample_ids = NULL,
    feature_ids = NULL,
    state = state %||% default_state(),
    provenance = NULL
  )
}

# Create a community_estimates object already in CLR state, for use in
# aitchison_distance tests.
#
# @param method Must be divnet
#
# CLR values are small integers, so expected Aitchison distances
# (Euclidean distances in CLR space) can be verified by hand.
#
# community_estimate:
#   sample_1: CLR = (-1,  0,  1) <- (1, 2, 4) log2-CLR
#   sample_2: CLR = ( 1,  0, -1) <- (4, 2, 1) log2-CLR
#
# Expected Aitchison distance: d(sample_1, sample_2) = sqrt(8) = 2*sqrt(2)
#
# Replicate distances d(sample_1, sample_2):
#   rep1: same as community_estimate              -> 2*sqrt(2)
#   rep2: all zeros (uniform composition)         -> 0
#   rep3: (-4, 0, 4) / ( 4, 0, -4) (wider spread) -> 8*sqrt(2)
#   rep4: ( 1, 0,-1) / (-1, 0,  1) (swapped)      -> 2*sqrt(2)
#
make_clr_community_estimates <- function(method) {
  sample_ids <- c("sample_1", "sample_2")
  feature_ids <- c("asv_1", "asv_2", "asv_3")

  clr_mat <- function(values) {
    matrix(
      values,
      byrow = TRUE,
      nrow = 2,
      dimnames = list(sample_ids, feature_ids)
    )
  }

  community_estimate <- clr_mat(c(-1, 0, 1, 1, 0, -1))

  replicates <- list(
    clr_mat(c(-1, 0, 1, 1, 0, -1)), # rep1: same as main -> 2*sqrt(2)
    clr_mat(c(0, 0, 0, 0, 0, 0)), #   rep2: uniform      -> 0
    clr_mat(c(-4, 0, 4, 4, 0, -4)), # rep3: wider spread -> 8*sqrt(2)
    clr_mat(c(1, 0, -1, -1, 0, 1)) #  rep4: swapped      -> 2*sqrt(2)
  )

  data_type <- "clr"
  sample_data <- data.frame(row.names = sample_ids)
  provenance <- new_provenance()

  if (method == "divnet") {
    new_divnet_community_estimates(
      community_estimate = community_estimate,
      replicates = replicates,
      data_type = data_type,
      log_base = if (identical(data_type, "clr")) 2 else NULL,
      sample_ids = sample_ids,
      feature_ids = feature_ids,
      sample_data = sample_data,
      provenance = provenance
    )
  } else {
    stop("Unknown method: ", method)
  }
}

# Input for the reference tests of the permutation methods (permanova(),
# permdisp(), symmetric_phi()): six samples in two groups of three, so permdisp()
# has the three samples per group it needs, and no zeros, so clr() applies
# directly. Changing it changes every reference value pinned against it.
reference_clr_dataset <- function() {
  counts <- matrix(
    # fmt: skip
    c(
      12, 30, 5, 41,
      9, 25, 7, 38,
      15, 28, 4, 45,
      40, 10, 22, 6,
      35, 14, 18, 9,
      44, 8, 25, 5
    ),
    nrow = 6,
    byrow = TRUE,
    dimnames = list(paste0("sample_", 1:6), paste0("asv_", 1:4))
  )
  sample_data <- data.frame(
    group = rep(c("a", "b"), each = 3),
    row.names = rownames(counts)
  )

  micropraxis(counts = counts, sample_data = sample_data) |> clr(log_base = 2)
}

# Input of the scikit-bio oracle tests of permanova() and permdisp(), as a CLR
# dataset. data-raw/oracles/scikit_bio.py writes the counts and sample data
# alongside the scikit-bio results computed from them. The CLR uses the natural
# log, as scikit-bio's does.
scikit_bio_oracle_dataset <- function() {
  directory <- test_path("fixtures", "scikit_bio")
  counts <- utils::read.delim(
    file.path(directory, "counts.tsv"),
    row.names = "sample_id"
  ) |>
    as.matrix()
  sample_data <- utils::read.delim(
    file.path(directory, "sample_data.tsv"),
    row.names = "sample_id"
  )

  micropraxis(counts = counts, sample_data = sample_data) |>
    clr(log_base = exp(1))
}

# A small count table for the descriptive statistics tables
# (sample_statistics(), feature_statistics(), group_statistics(),
# group_overview()), small enough to check every value by hand.
#
#         f1  f2  f3  f4   reads  features
#   s1     5   0   1   0       6         2
#   s2     0   2   0   0       2         1
#   s3     1   0   0   0       1         1
#   s4     0   0   4   1       5         2
#
# With the default groups, group "a" (s2, s4) observes f2, f3, and f4, and
# group "z" (s1, s3) observes f1 and f3.
statistics_test_dataset <- function(groups = c("z", "a", "z", "a")) {
  counts <- matrix(
    # fmt: skip
    c(
      5, 0, 1, 0,
      0, 2, 0, 0,
      1, 0, 0, 0,
      0, 0, 4, 1
    ),
    nrow = 4,
    byrow = TRUE,
    dimnames = list(c("s1", "s2", "s3", "s4"), c("f1", "f2", "f3", "f4"))
  )

  micropraxis(
    counts = counts,
    sample_data = data.frame(group = groups, row.names = rownames(counts))
  )
}

# The toy table of statistics_test_dataset() with a taxonomy. Group "a" is s2
# and s4, and group "z" is s1 and s3.
#
#        domain    phylum     genus           reads  path at genus
#   f1   Bacteria  Bacillota  Lactobacillus       6  Bacteria;Bacillota;Lactobacillus
#   f2   Bacteria  Bacillota  NA                  2  Bacteria;Bacillota;NA
#   f3   Bacteria  NA         NA                  5  Bacteria;NA;NA
#   f4   Bacteria  Bacillota  NA                  1  Bacteria;Bacillota;NA
#
# At genus, f2, f3, and f4 are unassigned (8 of 14 reads), and grouping gives
# three features, two of them unassigned.
taxonomy_test_dataset <- function() {
  x <- statistics_test_dataset()

  micropraxis(
    counts = x$counts,
    sample_data = x$sample_data,
    taxonomy = data.frame(
      domain = rep("Bacteria", 4),
      phylum = c("Bacillota", "Bacillota", NA, "Bacillota"),
      genus = c("Lactobacillus", NA, NA, NA),
      row.names = colnames(x$counts)
    )
  )
}
