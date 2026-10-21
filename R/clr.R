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
#' @param base A finite numeric scalar greater than zero and unequal to one.
#'   The same base is used for the point estimate and every replicate, when
#'   replicates are present. Common choices are `2`, `exp(1)`, and `10`.
#'
#' @details
#' No single logarithm base is enforced at this transformation step. Users
#' planning to call [linda()] must use `base = 2`. At present, [linda()] is
#' the only package analysis requiring base 2, to match the output units
#' and base-2 back-transformation of the upstream LinDA R implementation.
#'
#' [pca()], [aitchison_distance()], [permdisp()], [permanova()], and [phis()]
#' do not require base 2. Keep the same base for the point and all replicates.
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
  validate_clr_base(base)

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
  validate_clr_base(base)

  x$community_estimate <- do_clr(x$community_estimate, base = base)

  x$replicates <- lapply(x$replicates, do_clr, base = base)

  data_type(x) <- "clr"

  x <- add_step(x, step = "clr", args = list(base = base), call = match.call())

  audit_community_estimates(x)
}

do_clr <- function(counts, base) {
  log_counts <- log(counts, base = base)
  log_counts - rowMeans(log_counts)
}

clr_check_x <- function(x) {
  if (feature_count(x) < 2) {
    stop_assertion(
      "the count table must have at least two features",
      call = "clr"
    )
  }
}

# Check the requested logarithm base before transforming any matrices.
validate_clr_base <- function(base) {
  if (!is.numeric(base) || is.complex(base) || length(base) != 1L ||
      !is.finite(base) || base <= 0 || base == 1) {
    stop_assertion(
      "`base` must be a finite positive number other than 1.",
      call = "clr"
    )
  }
}
