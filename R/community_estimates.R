# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `community_estimates` object constructor. Does no validation.

new_dirichlet_community_estimates <- function(
  community_estimate,
  replicates,
  data_type,
  sample_ids,
  feature_ids,
  sample_data,
  provenance,
  log_base = NULL
) {
  structure(
    list(
      community_estimate = community_estimate,
      replicates = replicates,
      data_type = data_type,
      log_base = log_base,
      sample_ids = sample_ids,
      feature_ids = feature_ids,
      sample_data = sample_data,
      provenance = provenance
    ),
    class = c(
      "micropraxis_dirichlet_community_estimates",
      "micropraxis_community_estimates",
      "micropraxis"
    )
  )
}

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
  structure(
    list(
      community_estimate = community_estimate,
      replicates = replicates,
      data_type = data_type,
      log_base = log_base,
      sample_ids = sample_ids,
      feature_ids = feature_ids,
      sample_data = sample_data,
      provenance = provenance
    ),
    class = c(
      "micropraxis_divnet_community_estimates",
      "micropraxis_community_estimates",
      "micropraxis"
    )
  )
}

#' Test whether an object contains community estimates.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_community_estimates <- function(x) {
  inherits(x, "micropraxis_community_estimates")
}

#' Test whether an object contains Dirichlet community estimates.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_dirichlet_community_estimates <- function(x) {
  inherits(x, "micropraxis_dirichlet_community_estimates")
}

#' Test whether an object contains DivNet community estimates.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_divnet_community_estimates <- function(x) {
  inherits(x, "micropraxis_divnet_community_estimates")
}


#' @rdname community_estimate
#' @export
community_estimate.micropraxis_community_estimates <- function(x) {
  x$community_estimate
}

#' @rdname community_estimate
#' @export
`community_estimate<-.micropraxis_community_estimates` <- function(x, value) {
  x$community_estimate <- value
  x
}

#' @rdname data_type
#' @export
data_type.micropraxis_community_estimates <- function(x) {
  x$data_type
}

#' @rdname data_type
#' @export
`data_type<-.micropraxis_community_estimates` <- function(x, value) {
  x$data_type <- value
  x
}


#' @rdname provenance
#' @export
provenance.micropraxis_community_estimates <- function(x) {
  x$provenance
}

#' @rdname provenance
#' @export
`provenance<-.micropraxis_community_estimates` <- function(x, value) {
  x$provenance <- value
  x
}

#' @rdname replicates
#' @export
replicates.micropraxis_community_estimates <- function(x) {
  x$replicates
}

#' @rdname replicates
#' @export
`replicates<-.micropraxis_community_estimates` <- function(x, value) {
  x$replicates <- value
  x
}

#' @rdname sample_data
#' @export
sample_data.micropraxis_community_estimates <- function(x) {
  x$sample_data
}

#' @rdname sample_data
#' @export
`sample_data<-.micropraxis_community_estimates` <- function(x, value) {
  x$sample_data <- value
  x
}

# Shared invariant checks for community_estimates objects. stop_fn controls which error
# class is thrown: stop_assertion (user context) or stop_internal (audit).
#
# This indirection is so we can show better error messages to users depending on
# context in which the error occurs.
check_community_estimates_fields <- function(x, stop_fn) {
  # TODO: check type of x
  # TODO: check the sample_data field

  # TODO: actually check these
  community_estimate <- x$community_estimate
  # replicates <- x$replicates

  sample_ids <- x$sample_ids
  feature_ids <- x$feature_ids
  provenance <- x$provenance

  # Type checks --------------------------------------------------------------

  # TODO: check the matrices/data frames

  if (anyNA(community_estimate)) {
    # TODO: add test for this
    stop_fn("community_estimate must not contain NA values")
  }

  if (!is.character(sample_ids) || anyNA(sample_ids)) {
    stop_fn("sample_ids must be a non-NA character vector")
  }

  if (!is.character(feature_ids) || anyNA(feature_ids)) {
    stop_fn("feature_ids must be a non-NA character vector")
  }

  if (!is.list(provenance)) {
    stop_fn("provenance must be a list")
  }

  # TODO: these data_type checks are very similar to the ones in state.R
  # TODO: put count back in if we do some sort of dirichlet-multinomial
  #       estimates later.
  allowed_data_types <- c("proportions", "clr")
  current_data_type <- data_type(x)
  data_type_good <- is.character(current_data_type) &&
    length(current_data_type) == 1 &&
    current_data_type %in% allowed_data_types
  if (!data_type_good) {
    stop_fn("data_type must be one of 'proportions', 'clr'")
  }

  log_base_good <- if (identical(current_data_type, "clr")) {
    !is.null(x$log_base) && !is_invalid_log_base(x$log_base)
  } else {
    is.null(x$log_base)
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

  # TODO: check that matrices have correct dimensions

  if (anyDuplicated(sample_ids) > 0) {
    stop_fn("sample_ids must be unique")
  }

  if (anyDuplicated(feature_ids) > 0) {
    stop_fn("feature_ids must be unique")
  }

  # Cross-field consistency checks -------------------------------------------

  # Stuff like this...
  # if (!identical(names(values), mpd$sample_ids)) {
  #   stop_fn("names(values) must be identical to mpd$sample_ids")
  # }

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

  # TODO: check replicates too

  x
}

# Called when constructing an community_estimates object from user-supplied inputs.
# Throws assertion_error on failure.
validate_community_estimates <- function(x) {
  check_community_estimates_fields(x, stop_fn = stop_assertion)
}

# Called at the end of community_estimates-producing functions (e.g. shannon) to verify
# the package produced a well-formed object. Throws internal_error on failure.
audit_community_estimates <- function(x) {
  check_community_estimates_fields(x, stop_fn = stop_internal)
}
