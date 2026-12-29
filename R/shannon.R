# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Shannon diversity index
#'
#' Computes the Shannon diversity index for each sample in a micropraxis object.
#' Shannon entropy is calculated as:
#'
#' `H = -sum(p * log(p, log_base))`
#'
#' where `p` is the vector of relative abundances for a sample. Zeros are
#' excluded before calculation, consistent with the convention that
#' `0 * log(0) = 0`.
#'
#' @param x A dataset of untransformed counts, or DivNet community estimates
#'   of untransformed proportions.
#' @param log_base The base of the logarithm, a single finite positive number
#'   other than 1. Common options are `2` for bits, `10` for decimal digits, or
#'   `exp(1)` for nats.
#'
#' @return A `micropraxis_alpha` object, or a `micropraxis_quantified_alpha`
#'   object when `x` holds DivNet community estimates (see
#'   [micropraxis_classes]). Both are lists with these fields:
#'   \describe{
#'     \item{`values`}{A numeric vector of Shannon diversity, one entry per
#'       sample, named by sample ID.}
#'     \item{`method`}{The name of the diversity index, `"shannon"`.}
#'   }
#'   A `micropraxis_quantified_alpha` object also has:
#'   \describe{
#'     \item{`variances`}{A numeric vector of the variance of each sample's
#'       diversity across the bootstrap replicates of the estimates, in the
#'       same order and with the same names as `values`.}
#'   }
#'   The provenance is available with [provenance()].
#'
#' @section Validation:
#' Willis and Martin (2022) describe and evaluate DivNet's diversity estimates,
#' including Shannon diversity, and their bootstrap variances. For DivNet
#' community estimates, this function computes Shannon diversity from the
#' estimates and takes its variance across their bootstrap replicates, as
#' DivNet does.
#'
#' @references Shannon, C. E. 1948. "A Mathematical Theory of Communication."
#' Bell System Technical Journal 27 (4): 623–56.
#'
#' @references Willis, Amy D., and Bryan D. Martin. 2022. “Estimating Diversity
#' in Networked Ecological Communities.” Biostatistics (Oxford, England) 23 (1):
#' 207–22.
#'
#' @export
#'
shannon <- function(x, log_base) UseMethod("shannon")

#' @rdname shannon
#' @export
shannon.default <- function(x, log_base) {
  stop_dispatch(
    generic = "shannon",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname shannon
#' @export
shannon.micropraxis_dataset <- function(x, log_base) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)
  assert_data_type(
    x,
    allowed = "counts",
    call = user_call
  )
  validate_log_base(log_base, call = user_call)

  main_shannon_values <- do_shannon(x$counts, log_base)

  assemble_shannon(x, log_base, main_shannon_values, call = match.call())
}

#' @rdname shannon
#' @export
shannon.micropraxis_divnet_community_estimates <- function(x, log_base) {
  user_call <- sys.call(-1L)

  validate_community_estimates(x, call = user_call)
  assert_data_type(x, allowed = "proportions", call = user_call)
  validate_log_base(log_base, call = user_call)

  replicate_shannon_values <- replicate_shannon_values(x, log_base)

  main_shannon_values <- do_shannon(x$community_estimate, log_base)

  assemble_quantified_shannon(
    x = x,
    log_base = log_base,
    main_shannon_values = main_shannon_values,
    replicate_shannon_values = replicate_shannon_values,
    call = match.call()
  )
}

replicate_shannon_values <- function(x, log_base) {
  replicate_shannon_values <- sapply(
    x$replicates,
    do_shannon,
    log_base = log_base
  )
  # When x has only one sample, sapply returns a vector instead of a matrix.
  # Force it to a matrix so that apply() works correctly in both cases.
  if (!is.matrix(replicate_shannon_values)) {
    replicate_shannon_values <- matrix(
      replicate_shannon_values,
      nrow = 1,
      dimnames = list(sample_ids(x), NULL)
    )
  }

  replicate_shannon_values
}


# `call` is the user's call to the shannon() method, recorded in provenance.
# match.call() here would record this helper's call instead.
assemble_shannon <- function(x, log_base, main_shannon_values, call) {
  names(main_shannon_values) <- sample_ids(x)

  provenance <- provenance(x) |>
    append_step(
      step = "shannon",
      arguments = list(log_base = log_base),
      call = call
    )

  alpha <- new_alpha(
    values = main_shannon_values,
    method = "shannon",
    provenance = provenance
  )

  audit_alpha(alpha)

  alpha
}

assemble_quantified_shannon <- function(
  x,
  log_base,
  main_shannon_values,
  replicate_shannon_values,
  call
) {
  variances <- apply(replicate_shannon_values, 1, stats::var, na.rm = TRUE)

  if (length(main_shannon_values) != length(variances)) {
    stop_internal(
      "main_shannon_values and variances must have the same length",
      call = quote(shannon())
    )
  }

  provenance <- provenance(x) |>
    append_step(
      step = "shannon",
      arguments = list(log_base = log_base),
      call = call
    )

  quantified_alpha <- new_quantified_alpha(
    values = main_shannon_values,
    variances = variances,
    method = "shannon",
    provenance = provenance
  )

  audit_quantified_alpha(quantified_alpha)

  quantified_alpha
}

do_shannon <- function(sample_x_feature_data, log_base) {
  apply(sample_x_feature_data, 1, do_shannon_sample, log_base = log_base)
}

do_shannon_sample <- function(sample, log_base) {
  proportions <- sample / sum(sample)
  proportions <- proportions[proportions > 0]
  -sum(proportions * log(proportions, base = log_base))
}
