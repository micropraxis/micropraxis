# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `community_estimates` object constructor. Does no validation.

new_divnet_community_estimates <- function(
  community_estimate,
  replicates,
  data_type,
  sample_ids,
  feature_ids,
  sample_data,
  provenance,
  log_base = NULL
) {
  new_micropraxis_object(
    list(
      community_estimate = community_estimate,
      replicates = replicates,
      sample_data = sample_data
    ),
    class = c(
      "micropraxis_divnet_community_estimates",
      "micropraxis_community_estimates"
    ),
    attributes = list(
      micropraxis_data_type = data_type,
      micropraxis_log_base = log_base,
      micropraxis_sample_ids = sample_ids,
      micropraxis_feature_ids = feature_ids,
      micropraxis_provenance = provenance
    )
  )
}

# Shared invariant checks for community_estimates objects. stop_fn controls which error
# class is thrown: stop_argument (user context) or stop_internal (audit).
#
# This indirection is so we can show better error messages to users depending on
# context in which the error occurs.
check_community_estimates_fields <- function(x, stop_fn) {
  if (!inherits(x, "micropraxis_community_estimates")) {
    stop_fn("x must be a micropraxis_community_estimates object")
  }

  community_estimate <- x$community_estimate
  replicates <- x$replicates
  sample_data <- x$sample_data

  sample_ids <- attr(x, "micropraxis_sample_ids", exact = TRUE)
  feature_ids <- attr(x, "micropraxis_feature_ids", exact = TRUE)
  provenance <- attr(x, "micropraxis_provenance", exact = TRUE)

  # Type checks --------------------------------------------------------------

  if (!is_finite_numeric_matrix(community_estimate)) {
    stop_fn("community_estimate must be a numeric matrix of finite values")
  }

  # Every method's estimates have at least one replicate: variance estimates
  # come from them.
  if (!is.list(replicates) || length(replicates) == 0) {
    stop_fn("replicates must be a non-empty list")
  }

  replicates_good <- vapply(
    replicates,
    is_finite_numeric_matrix,
    FUN.VALUE = logical(1L)
  )
  if (!all(replicates_good)) {
    stop_fn("each replicate must be a numeric matrix of finite values")
  }

  if (!is.data.frame(sample_data)) {
    stop_fn("sample_data must be a data frame")
  }

  if (!is.character(sample_ids) || anyNA(sample_ids)) {
    stop_fn("sample_ids must be a non-NA character vector")
  }

  if (!is.character(feature_ids) || anyNA(feature_ids)) {
    stop_fn("feature_ids must be a non-NA character vector")
  }

  if (!inherits(provenance, "micropraxis_provenance")) {
    stop_fn("provenance must be a micropraxis_provenance object")
  }

  allowed_data_types <- c("proportions", "clr")
  current_data_type <- data_type(x)
  data_type_good <- is.character(current_data_type) &&
    length(current_data_type) == 1 &&
    current_data_type %in% allowed_data_types
  if (!data_type_good) {
    stop_fn("data_type must be one of 'proportions', 'clr'")
  }

  current_log_base <- log_base(x)
  log_base_good <- if (identical(current_data_type, "clr")) {
    !is.null(current_log_base) && !is_invalid_log_base(current_log_base)
  } else {
    is.null(current_log_base)
  }
  if (!log_base_good) {
    stop_fn(
      paste0(
        "log_base must be a finite positive number other than 1 when ",
        "data_type is 'clr', and NULL otherwise"
      )
    )
  }

  # Structure checks ---------------------------------------------------------

  if (anyDuplicated(sample_ids) > 0) {
    stop_fn("sample_ids must be unique")
  }

  if (anyDuplicated(feature_ids) > 0) {
    stop_fn("feature_ids must be unique")
  }

  # Cross-field consistency checks -------------------------------------------

  if (length(sample_ids) != nrow(community_estimate)) {
    stop_fn("length of sample_ids must equal nrow(community_estimate)")
  }

  if (length(feature_ids) != ncol(community_estimate)) {
    stop_fn("length of feature_ids must equal ncol(community_estimate)")
  }

  if (!identical(rownames(community_estimate), sample_ids)) {
    stop_fn("rownames(community_estimate) must be identical to sample_ids")
  }

  if (!identical(colnames(community_estimate), feature_ids)) {
    stop_fn("colnames(community_estimate) must be identical to feature_ids")
  }

  if (!identical(rownames(sample_data), sample_ids)) {
    stop_fn("rownames(sample_data) must be identical to sample_ids")
  }

  # Comparing dimnames also compares shape, since the dimnames of
  # community_estimate were checked against the IDs above.
  replicate_dimnames_good <- vapply(
    replicates,
    function(replicate) {
      identical(dimnames(replicate), dimnames(community_estimate))
    },
    FUN.VALUE = logical(1L)
  )
  if (!all(replicate_dimnames_good)) {
    stop_fn("each replicate must have the same dimnames as community_estimate")
  }

  x
}

is_finite_numeric_matrix <- function(x) {
  is.matrix(x) && is.numeric(x) && all(is.finite(x))
}

# Called when constructing an community_estimates object from user-supplied inputs.
# Throws argument_error on failure.
#
# `call` is the user's call to the public function, which the errors name.
validate_community_estimates <- function(x, call) {
  # An object from another major may have a different structure, so check its
  # version before its fields: a field error would hide the real cause.
  check_object_version(x, call = call)
  check_community_estimates_fields(
    x,
    stop_fn = function(message) stop_argument(message, call = call)
  )
}

# Called at the end of community_estimates-producing functions (e.g. shannon) to verify
# the package produced a well-formed object. Throws internal_error on failure.
audit_community_estimates <- function(x) {
  audit_object_version(x)
  check_community_estimates_fields(x, stop_fn = stop_internal)
  invisible(x)
}
