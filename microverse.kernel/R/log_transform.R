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
#' The `mvd` object must have zeros replaced before calling this function;
#' use [replace_zeros_pseudocount()] or an equivalent.
#'
#' @param x An `mvd` object with `data_type` `"counts"` or
#'   `"relative_abundance"` and `zeros_replaced` `TRUE`.
#' @param base The base of the logarithm.
#'
#' @return An `mvd` object with CLR-transformed counts.
#'
#' @export
#'
clr <- function(x, base) {
  assert_data_type(
    x,
    allowed = c("counts", "relative_abundance"),
    call = "clr"
  )
  # TODO: this function really needs to be checking if zeros have been replaced,
  # or there were no zeros to start with.
  assert_zeros_replaced(x, call = "clr")

  # apply over rows returns a features x samples matrix; transpose restores
  # the expected samples x features layout.
  x$counts <- t(apply(x$counts, 1, function(row) {
    log(row, base = base) - mean(log(row, base = base))
  }))

  x$state$data_type <- "clr"

  x <- add_step(x, step = "clr", args = list(base = base))

  audit_mvd(x)
}
