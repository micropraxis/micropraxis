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
#' @return A `symmetric_dissimilarity` object whose `distances` matrix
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
aitchison_distance.micropraxis_community_estimates <- function(x) {
  validate_community_estimates(x)

  assert_data_type(x, allowed = "clr", call = "aitchison_distance")

  replicate_distances <- replicates(x) |>
    lapply(function(sample_by_feature_matrix) {
      as.matrix(stats::dist(sample_by_feature_matrix, method = "euclidean"))
    })

  # How to calculate the "estimate" depends on the method. DivNet uses the
  # modeled community for the main values, while Dirichlet needs to use the mean
  # of the measure calculated on each replicate.
  if (method(x) == "divnet") {
    main_distances <- as.matrix(stats::dist(
      community_estimate(x),
      method = "euclidean"
    ))
  } else if (method(x) == "dirichlet") {
    main_distances <- Reduce("+", replicate_distances) /
      length(replicate_distances)
  } else {
    stop_assertion(
      message = paste0(
        "aitchison_distance only works on community_estimates objects with methods divnet or dirichlet. Got: ",
        method(x)
      ),
      call = "aitchison_distance.micropraxis_community_estimates"
    )
  }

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
    append_step(step = "aitchison_distance", args = list())

  new_symmetric_dissimilarity(
    values = main_distances,
    variances = variance_distances,
    method = "aitchison",
    provenance = provenance
  ) |>
    audit_symmetric_dissimilarity()
}
