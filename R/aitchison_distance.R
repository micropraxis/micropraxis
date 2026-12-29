# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Aitchison distance
#'
#' Computes the Aitchison distance between all pairs of samples in a community
#' estimates object. Aitchison distance is the Euclidean distance in
#' CLR-transformed space:
#'
#' `d(x, y) = sqrt(sum((clr(x) - clr(y))^2))`
#'
#' The dataset must have CLR-transformed counts applied via
#' [micropraxis::clr()] before calling this function.
#'
#' @param x A CLR-transformed object, as made by [clr()].
#'
#' @return A `micropraxis_dissimilarity` object, or a
#'   `micropraxis_quantified_dissimilarity` object when `x` holds DivNet
#'   community estimates (see [micropraxis_classes]). Both are lists with these
#'   fields:
#'   \describe{
#'     \item{`values`}{A symmetric numeric matrix of the Aitchison distance
#'       between each pair of samples, with one row and one column per sample
#'       and the sample IDs as row and column names. The diagonal is zero.}
#'     \item{`method`}{The name of the distance, `"aitchison"`.}
#'   }
#'   A `micropraxis_quantified_dissimilarity` object also has:
#'   \describe{
#'     \item{`variances`}{A numeric matrix of the variance of each distance
#'       across the bootstrap replicates of the estimates, with the same shape
#'       and dimnames as `values`.}
#'   }
#'   The provenance is available with [provenance()].
#'
#' @section Validation:
#' Willis and Martin (2022) describe and evaluate DivNet's diversity estimates
#' and their bootstrap variances, but do not evaluate Aitchison distance. The
#' original DivNet implementation added Aitchison distance as a beta diversity
#' measure on its community estimates
#' (<https://github.com/adw96/DivNet/issues/27>), computed as the Euclidean
#' distance between CLR-transformed estimates. This function computes the
#' distance the same way, and takes its variance across the bootstrap
#' replicates of the estimates, as DivNet does for its other beta diversity
#' measures. The variances therefore rest on the DivNet implementation rather
#' than on a specific published evaluation.
#'
#' @references Willis, Amy D., and Bryan D. Martin. 2022. “Estimating Diversity
#' in Networked Ecological Communities.” Biostatistics (Oxford, England) 23 (1):
#' 207–22.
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
aitchison_distance.micropraxis_dataset <- function(x) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)

  assert_data_type(x, allowed = "clr", call = user_call)

  main_distances <- as.matrix(stats::dist(x$counts, method = "euclidean"))

  assemble_aitchison_distance(x, main_distances, call = match.call())
}

#' @rdname aitchison_distance
#' @export
aitchison_distance.micropraxis_divnet_community_estimates <- function(x) {
  user_call <- sys.call(-1L)

  validate_community_estimates(x, call = user_call)

  assert_data_type(x, allowed = "clr", call = user_call)

  replicate_distances <- replicate_distances(x)

  main_distances <- as.matrix(stats::dist(
    x$community_estimate,
    method = "euclidean"
  ))

  assemble_aitchison_distance_estimate(
    x,
    main_distances,
    replicate_distances,
    call = match.call()
  )
}

# Raw pairwise Aitchison distance calculation for a single sample-by-feature
# matrix of CLR-transformed values. Ignores dataset machinery entirely.
do_aitchison_distance <- function(sample_by_feature_matrix) {
  as.matrix(stats::dist(sample_by_feature_matrix, method = "euclidean"))
}

# Computes do_aitchison_distance() for each replicate in x, returning a list
# of n_samples x n_samples matrices, one per replicate.
replicate_distances <- function(x) {
  x$replicates |> lapply(do_aitchison_distance)
}

# Assembles the final dissimilarity object from precomputed main
# and per-replicate distance matrices, handling variance, naming, and
# provenance -- the dataset-aware machinery shared by both dispatch methods.
# `call` is the user's call to the aitchison_distance() method, recorded in
# provenance. match.call() here would record this helper's call instead.
assemble_aitchison_distance_estimate <- function(
  x,
  main_distances,
  replicate_distances,
  call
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
    append_step(step = "aitchison_distance", arguments = list(), call = call)

  quantified_dissimilarity <- new_quantified_dissimilarity(
    values = main_distances,
    variances = variance_distances,
    method = "aitchison",
    provenance = provenance
  )

  audit_quantified_dissimilarity(quantified_dissimilarity)

  quantified_dissimilarity
}

# Assembles the final dissimilarity object from precomputed main
# and per-replicate distance matrices, handling variance, naming, and
# provenance -- the dataset-aware machinery shared by both dispatch methods.
# `call` is the user's call to the aitchison_distance() method, recorded in
# provenance. match.call() here would record this helper's call instead.
assemble_aitchison_distance <- function(x, main_distances, call) {
  # dist() should preserve the row names in Labels attr, and as.matrix, should
  # preserve those too. Given that, this should be redundant, but let's be
  # explicit about it anyway.

  rownames(main_distances) <- sample_ids(x)
  colnames(main_distances) <- sample_ids(x)

  provenance <- provenance(x) |>
    append_step(step = "aitchison_distance", arguments = list(), call = call)

  dissimilarity <- new_dissimilarity(
    values = main_distances,
    method = "aitchison",
    provenance = provenance
  )

  audit_dissimilarity(dissimilarity)

  dissimilarity
}
