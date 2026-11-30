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
#' @param x A dataset with `data_type` `"counts"`, or community estimates with
#' `data_type` `"proportions"`, with no zeros in the data.
#'
#' @param base A finite numeric scalar greater than zero and unequal to one.
#'   The same base is used for the point estimate and every replicate, when
#'   replicates are present. Common choices are `2`, `exp(1)`, and `10`.
#'
#' @return A data object of the same class as `x` with CLR-transformed counts.
#'
#' @export
#'
clr <- function(x, base) UseMethod("clr")

#' @rdname clr
#' @export
clr.default <- function(x, base) {
  stop_dispatch(
    generic = "clr",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname clr
#' @export
clr.micropraxis_dataset <- function(x, base) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)

  assert_data_type(
    x,
    # TODO: could use an assertion to make sure these are actually valid data_types
    allowed = "counts",
    call = user_call
  )
  assert_zeros_absent(x, call = user_call)

  clr_check_x(x)
  validate_log_base(base, call = user_call)

  x$counts <- do_clr(x$counts, base)

  state <- attr(x, "micropraxis_state", exact = TRUE)
  state$data_type <- "clr"
  state$log_base <- base
  attr(x, "micropraxis_state") <- state

  x <- add_step(x, step = "clr", arguments = list(base = base), call = match.call())

  audit_dataset(x)
}

#' @rdname clr
#' @export
clr.micropraxis_community_estimates <- function(x, base) {
  user_call <- sys.call(-1L)

  validate_community_estimates(x, call = user_call)

  assert_data_type(
    x,
    # TODO: could use an assertion to make sure these are actually valid data_types
    allowed = "proportions",
    call = user_call
  )
  assert_zeros_absent(x, call = user_call)

  clr_check_x(x)
  validate_log_base(base, call = user_call)

  x$community_estimate <- do_clr(x$community_estimate, base = base)

  x$replicates <- lapply(x$replicates, do_clr, base = base)

  attr(x, "micropraxis_data_type") <- "clr"
  attr(x, "micropraxis_log_base") <- base

  x <- add_step(x, step = "clr", arguments = list(base = base), call = match.call())

  audit_community_estimates(x)
}

do_clr <- function(counts, base) {
  log_counts <- log(counts, base = base)
  log_counts - rowMeans(log_counts)
}

# Valid datasets and community estimates always have at least two features, so
# failing this check means the package built an invalid object.
clr_check_x <- function(x) {
  if (feature_count(x) < 2) {
    stop_internal(
      "the count table must have at least two features",
      call = quote(clr())
    )
  }
}

# Check the requested logarithm base before transforming any matrices. Shared
# by clr() and shannon(), which both take a `base` argument.
validate_log_base <- function(base, call) {
  if (is_invalid_log_base(base)) {
    stop_assertion(
      "`base` must be a finite positive number other than 1.",
      call = call
    )
  }
}

is_invalid_log_base <- function(base) {
  !is.numeric(base) ||
    is.complex(base) ||
    length(base) != 1L ||
    !is.finite(base) ||
    base <= 0 ||
    base == 1
}
