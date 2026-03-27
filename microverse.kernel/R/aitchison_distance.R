# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

#' Aitchison distance
#'
#' Computes the Aitchison distance between all pairs of samples in an
#' `mvd` object. Aitchison distance is the Euclidean distance in
#' CLR-transformed space:
#'
#' `d(x, y) = sqrt(sum((clr(x) - clr(y))^2))`
#'
#' The `mvd` object should have CLR-transformed counts applied via
#' [clr()] before calling this function.
#'
#' @param x An `mvd` object with CLR-transformed counts.
#'
#' @return A `symmetric_dissimilarity` object whose `distances` matrix
#'   has rows and columns corresponding to the samples in `x`.
#'
#' @export
#'
aitchison_distance <- function(x) {
  # TODO: validade input (state machine)

  # TODO: for now, this is assuming that user has already CLR transformed the data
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
    mvd = x,
    provenance = provenance
  ) |>
    validate_symmetric_dissimilarity()
}
