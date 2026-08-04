# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# START HERE: NEED THE NFEATURES NSAMPLES NVARIABLES AND OTHER GETTERS, SO THAT WE CAN DO CONSISTENCY CHECKS THAT WORK ACROSS IMPLS OF CLR

#' CLR transform
#'
#' Applies the centered log-ratio (CLR) transform to the data. Each sample is
#' transformed by subtracting the mean of the log-transformed values from each
#' individual log-transformed value:
#'
#' `clr(x) = log(x, base) - mean(log(x, base))`
#'
#' See <https://en.wikipedia.org/wiki/Compositional_data#Center_log_ratio_transform>.
#'
#' The data object must contain no zeros before calling this function. If zeros
#' are present, use [micropraxis::replace_zeros_pseudocount()] or an
#' equivalent before calling `clr()`.
#'
#' @param x An object with `data_type` `"counts"` or `"proportions"` and no
#' zeros in the counts matrix.
#'
#' @param base The base of the logarithm.
#'
#' @return A data object of the same class as `x` with CLR-transformed counts.
#'
#' @export
#'
clr <- function(x, base) UseMethod("clr")

#' @rdname clr
#' @export
clr.micropraxis_mpd <- function(x, base) {
  validate_mpd(x)

  assert_data_type(
    x,
    # TODO: could use an assertion to make sure these are actually valid data_types
    allowed = c("counts", "proportions"),
    call = "clr"
  )
  assert_zeros_absent(x, call = "clr")

  clr_check_x(x)

  x$counts <- do_clr(x$counts, base)

  data_type(x) <- "clr"

  x <- add_step(x, step = "clr", args = list(base = base), call = match.call())

  audit_mpd(x)
}

#' @rdname clr
#' @export
clr.micropraxis_community_estimates <- function(x, base) {
  validate_community_estimates(x)

  assert_data_type(
    x,
    # TODO: could use an assertion to make sure these are actually valid data_types
    allowed = c("counts", "proportions"),
    call = "clr"
  )
  assert_zeros_absent(x, call = "clr")

  clr_check_x(x)

  x$community_estimate <- do_clr(x$community_estimate, base = 2)

  x$replicates <- lapply(x$replicates, do_clr, base = base)

  data_type(x) <- "clr"

  x <- add_step(x, step = "clr", args = list(base = base), call = match.call())

  audit_community_estimates(x)
}

do_clr <- function(counts, base) {
  # apply over rows returns a features x samples matrix; transpose restores
  # the expected samples x features layout.

  t(apply(counts, 1, function(row) {
    log(row, base = base) - mean(log(row, base = base))
  }))
}

clr_check_x <- function(x) {
  if (feature_count(x) < 2) {
    stop_assertion(
      "the count table must have at least two features",
      call = "clr"
    )
  }
}
