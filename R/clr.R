# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# START HERE: NEED THE NFEATURES NSAMPLES NVARIABLES AND OTHER GETTERS, SO THAT WE CAN DO CONSISTENCY CHECKS THAT WORK ACROSS IMPLS OF CLR

#' CLR transform
#'
#' Applies the centered log-ratio (CLR) transform to the data. Each sample is
#' transformed by subtracting the mean of the log-transformed values from each
#' individual log-transformed value:
#'
#' `clr(x) = log(x, log_base) - mean(log(x, log_base))`
#'
#' See <https://en.wikipedia.org/wiki/Compositional_data#Center_log_ratio_transform>.
#'
#' The data object must contain no zeros before calling this function. If zeros
#' are present, use [micropraxis::replace_zeros_constant()] or an
#' equivalent before calling `clr()`.
#'
#' @param x A dataset with `data_type` `"counts"`, or community estimates with
#' `data_type` `"proportions"`, with no zeros in the data.
#'
#' @param log_base The base of the logarithm, a finite numeric scalar greater
#'   than zero and unequal to one. The same base is used for the point estimate
#'   and every replicate, when replicates are present. Common choices are `2`,
#'   `exp(1)`, and `10`.
#'
#' @return An object of the same class as `x`, with [data_type()] `"clr"` and
#'   [log_base()] `log_base`. For a dataset, the CLR-transformed counts replace
#'   the `counts` field, which keeps its name. For community estimates,
#'   `community_estimate` and each of `replicates` are transformed.
#'
#' @export
#'
clr <- function(x, log_base) UseMethod("clr")

#' @rdname clr
#' @export
clr.default <- function(x, log_base) {
  stop_dispatch(
    generic = "clr",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname clr
#' @export
clr.micropraxis_dataset <- function(x, log_base) {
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
  validate_log_base(log_base, call = user_call)

  x$counts <- do_clr(x$counts, log_base)

  state <- attr(x, "micropraxis_state", exact = TRUE)
  state$data_type <- "clr"
  state$log_base <- log_base
  attr(x, "micropraxis_state") <- state

  x <- add_step(
    x,
    step = "clr",
    arguments = list(log_base = log_base),
    call = match.call()
  )

  audit_dataset(x)
}

#' @rdname clr
#' @export
clr.micropraxis_community_estimates <- function(x, log_base) {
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
  validate_log_base(log_base, call = user_call)

  x$community_estimate <- do_clr(x$community_estimate, log_base = log_base)

  x$replicates <- lapply(x$replicates, do_clr, log_base = log_base)

  attr(x, "micropraxis_data_type") <- "clr"
  attr(x, "micropraxis_log_base") <- log_base

  x <- add_step(
    x,
    step = "clr",
    arguments = list(log_base = log_base),
    call = match.call()
  )

  audit_community_estimates(x)
}

do_clr <- function(counts, log_base) {
  log_counts <- log(counts, base = log_base)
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
# by clr() and shannon(), which both take a `log_base` argument.
validate_log_base <- function(log_base, call) {
  if (is_invalid_log_base(log_base)) {
    stop_assertion(
      "`log_base` must be a finite positive number other than 1.",
      call = call
    )
  }
}

is_invalid_log_base <- function(log_base) {
  !is.numeric(log_base) ||
    is.complex(log_base) ||
    length(log_base) != 1L ||
    !is.finite(log_base) ||
    log_base <= 0 ||
    log_base == 1
}
