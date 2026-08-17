# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Aitchison distance
#'
#' Computes the Aitchison distance between all pairs of samples in an community
#' estimates object. Aitchison distance is the Euclidean distance in
#' CLR-transformed space:
#'
#' `d(x, y) = sqrt(sum((clr(x) - clr(y))^2))`
#'
#' The `mpd` object must have CLR-transformed counts applied via
#' [micropraxis::clr()] before calling this function.
#'
#' @param x An object with `data_type` `"clr"`.
#'
#' @return A `dissimilarity` object whose `distances` matrix
#'   has rows and columns corresponding to the samples in `x`.
#'
#' @export
#'
aitchison_distance <- function(x) UseMethod("aitchison_distance")

#' @rdname aitchison_distance
#' @export
aitchison_distance.default <- function(x) {
  stop_dispatch(
    generic = "aitchison_distance",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname aitchison_distance
#' @export
aitchison_distance.micropraxis_mpd <- function(x) {
  validate_mpd(x)

  assert_data_type(x, allowed = "clr", call = "aitchison_distance")

  main_distances <- as.matrix(stats::dist(counts(x), method = "euclidean"))

  assemble_aitchison_distance(x, main_distances)
}

#' @rdname aitchison_distance
#' @export
aitchison_distance.micropraxis_dirichlet_community_estimates <- function(x) {
  validate_community_estimates(x)

  assert_data_type(x, allowed = "clr", call = "aitchison_distance")

  replicate_distances <- replicate_distances(x)

  main_distances <- Reduce("+", replicate_distances) /
    length(replicate_distances)

  assemble_aitchison_distance_estimate(x, main_distances, replicate_distances)
}

#' @rdname aitchison_distance
#' @export
aitchison_distance.micropraxis_divnet_community_estimates <- function(x) {
  validate_community_estimates(x)

  assert_data_type(x, allowed = "clr", call = "aitchison_distance")

  replicate_distances <- replicate_distances(x)

  main_distances <- as.matrix(stats::dist(
    community_estimate(x),
    method = "euclidean"
  ))

  assemble_aitchison_distance_estimate(x, main_distances, replicate_distances)
}

# Raw pairwise Aitchison distance calculation for a single sample-by-feature
# matrix of CLR-transformed values. Ignores mpd machinery entirely.
do_aitchison_distance <- function(sample_by_feature_matrix) {
  as.matrix(stats::dist(sample_by_feature_matrix, method = "euclidean"))
}

# Computes do_aitchison_distance() for each replicate in x, returning a list
# of n_samples x n_samples matrices, one per replicate.
replicate_distances <- function(x) {
  replicates(x) |> lapply(do_aitchison_distance)
}

# Assembles the final dissimilarity object from precomputed main
# and per-replicate distance matrices, handling variance, naming, and
# provenance -- the mpd-aware machinery shared by both dispatch methods.
assemble_aitchison_distance_estimate <- function(
  x,
  main_distances,
  replicate_distances
) {
  # Stack the list of n_samples X n_samples matrices into a single n_samples X
  # n_samples X n_replicates 3D array, then apply var() over MARGIN = c(1, 2) to
  # compute the variance at each [i, j] position across all replicates.
  arr <- simplify2array(replicate_distances)
  variance_distances <- apply(arr, MARGIN = c(1, 2), FUN = stats::var)

  # dist() should preserve the row names in Labels attr, and as.matrix, should
  # preserve those too. Given that, this should be redundant, but let's be
  # explicit about it anyway.

  rownames(main_distances) <- sample_ids(x)
  colnames(main_distances) <- sample_ids(x)

  rownames(variance_distances) <- sample_ids(x)
  colnames(variance_distances) <- sample_ids(x)

  provenance <- provenance(x) |>
    append_step(step = "aitchison_distance", args = list(), call = match.call())

  new_quantified_dissimilarity(
    values = main_distances,
    variances = variance_distances,
    method = "aitchison",
    provenance = provenance
  ) |>
    audit_quantified_dissimilarity()
}

# Assembles the final dissimilarity object from precomputed main
# and per-replicate distance matrices, handling variance, naming, and
# provenance -- the mpd-aware machinery shared by both dispatch methods.
assemble_aitchison_distance <- function(x, main_distances) {
  # dist() should preserve the row names in Labels attr, and as.matrix, should
  # preserve those too. Given that, this should be redundant, but let's be
  # explicit about it anyway.

  rownames(main_distances) <- sample_ids(x)
  colnames(main_distances) <- sample_ids(x)

  provenance <- provenance(x) |>
    append_step(step = "aitchison_distance", args = list(), call = match.call())

  new_dissimilarity(
    values = main_distances,
    method = "aitchison",
    provenance = provenance
  ) |>
    audit_dissimilarity()
}
