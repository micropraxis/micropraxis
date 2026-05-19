# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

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
#' The `mpd` object must contain no zeros before calling this function. If zeros
#' are present, use [micropraxis::replace_zeros_pseudocount()] or an
#' equivalent before calling `clr()`.
#'
#' @param x An `mpd` object with `data_type` `"counts"` or
#' `"relative_abundance"` and no zeros in the counts matrix.
#'
#' @param base The base of the logarithm.
#'
#' @return An `mpd` object with CLR-transformed counts.
#'
#' @export
#'
clr <- function(x, base) {
  validate_mpd(x)

  assert_data_type(
    x,
    # TODO: could use an assertion to make sure these are actually valid data_types
    allowed = c("counts", "proportions"),
    call = "clr"
  )
  assert_zeros_absent(x, call = "clr")

  # apply over rows returns a features x samples matrix; transpose restores
  # the expected samples x features layout.
  x$counts <- t(apply(x$counts, 1, function(row) {
    log(row, base = base) - mean(log(row, base = base))
  }))

  x$state$data_type <- "clr"

  x <- add_step(x, step = "clr", args = list(base = base))

  audit_mpd(x)
}
