# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

#' Shannon diversity index
#'
#' Computes the Shannon diversity index for each sample in an `mvd` object.
#' Shannon entropy is calculated as:
#'
#' `H = -sum(p * log(p, base))`
#'
#' where `p` is the vector of relative abundances for a sample. Zeros are
#' excluded before calculation, consistent with the convention that
#' `0 * log(0) = 0`.
#'
#' @param x An `mvd` object.
#' @param base The base of the logarithm. Common options are `2` for bits,
#'   `10` for decimal digits, or `exp(1)` for nats.
#'
#' @return An `alpha` object.
#'
#' @export
#'
shannon <- function(x, base) {
  # TODO: arg checks and state validation

  # TODO: should we make users calculate proportions on their own?
  #
  # TODO: should we check that these things are not already proportions? The
  # proportion calculation will yield the same result, but could their be slight
  # issue due to inprecision?
  values <- apply(x$counts, 1, function(row) {
    proportions <- row / sum(row)
    proportions <- proportions[proportions > 0]
    -sum(proportions * log(proportions, base = base))
  })

  provenance <- x$provenance |>
    append_step(step = "shannon", args = list(base = base))

  new_alpha(
    values = values,
    method = "shannon",
    mvd = x,
    provenance = provenance
  ) |>
    validate_alpha()
}
