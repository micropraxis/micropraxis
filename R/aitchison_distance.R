# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Aitchison distance
#'
#' Computes the Aitchison distance between all pairs of samples in an
#' `mpd` object. Aitchison distance is the Euclidean distance in
#' CLR-transformed space:
#'
#' `d(x, y) = sqrt(sum((clr(x) - clr(y))^2))`
#'
#' The `mpd` object must have CLR-transformed counts applied via
#' [micropraxis::clr()] before calling this function.
#'
#' @param x An `community_estimates` object with `data_type` `"clr"`.
#'
#' @return A `symmetric_dissimilarity` object whose `distances` matrix
#'   has rows and columns corresponding to the samples in `x`.
#'
#' @export
#'
aitchison_distance <- function(x) {
  validate_community_estimates(x)

  assert_data_type(x, allowed = "clr", call = "aitchison_distance")

  distances <- as.matrix(stats::dist(x$counts, method = "euclidean"))

  # dist() should preserve the row names in Labels attr, and as.matrix, should
  # preserve those too. Given that, this should be redundant, but let's be
  # explicit about it anyway.
  rownames(distances) <- x$sample_ids
  colnames(distances) <- x$sample_ids

  provenance <- x$provenance |>
    append_step(step = "aitchison_distance", args = list())

  new_symmetric_dissimilarity(
    distances = distances,
    method = "aitchison",
    mpd = x,
    provenance = provenance
  ) |>
    audit_symmetric_dissimilarity()
}
