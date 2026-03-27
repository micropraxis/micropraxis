# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

#' CLR transform
#'
#' Applies the centered log-ratio (CLR) transform to the counts matrix.
#' Each sample is transformed by subtracting the mean of the log-transformed
#' values from each individual log-transformed value:
#'
#' `clr(x) = log(x, base) - mean(log(x, base))`
#'
#' See <https://en.wikipedia.org/wiki/Compositional_data#Center_log_ratio_transform>.
#'
#' @param x An `mvd` object.
#' @param base The base of the logarithm.
#'
#' @return An `mvd` object with CLR-transformed counts.
#'
#' @export
#'
clr <- function(x, base) {
  # TODO: Check validaty of operation and args

  # apply over margin 1 returns features x sample matrix, so we need to
  # transpose it back to samples x features.
  x$counts <- t(apply(x$counts, 1, function(row) {
    log(row, base = base) - mean(log(row, base = base))
  }))

  x <- add_step(x, step = "clr", args = list(base = base))

  validate_mvd(x)
}
