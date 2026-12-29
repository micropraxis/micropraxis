# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `alpha` object constructor. Does no validation.
new_alpha <- function(
  values,
  method,
  provenance
) {
  new_micropraxis_object(
    list(
      values = values,
      method = method
    ),
    class = "micropraxis_alpha",
    attributes = list(micropraxis_provenance = provenance)
  )
}

# Internal `quantified_alpha` object constructor. Does no validation.
new_quantified_alpha <- function(
  values,
  variances,
  method,
  provenance
) {
  base <- new_alpha(values, method, provenance)
  base$variances <- variances
  class(base) <- c("micropraxis_quantified_alpha", class(base))
  base
}

# Shared invariant checks for all alpha objects. stop_fn controls which error
# class is thrown: stop_argument (user context) or stop_internal (audit).
#
# This indirection is so we can show better error messages to users depending on
# context in which the error occurs.
check_alpha_fields <- function(x, stop_fn) {
  if (!inherits(x, "micropraxis_alpha")) {
    stop_fn("x must be a micropraxis_alpha object")
  }

  values <- x$values
  method <- x$method
  provenance <- attr(x, "micropraxis_provenance", exact = TRUE)

  # Type checks --------------------------------------------------------------

  if (!is.numeric(values)) {
    stop_fn("values must be a numeric vector")
  }

  if (!is.character(method) || length(method) != 1 || is.na(method)) {
    stop_fn("method must be a single non-NA character string")
  }

  if (!inherits(provenance, "micropraxis_provenance")) {
    stop_fn("provenance must be a micropraxis_provenance object")
  }

  # Structure checks ---------------------------------------------------------

  if (length(values) == 0) {
    stop_fn("values must be non-empty")
  }

  if (is.null(names(values))) {
    stop_fn("values must be a named vector")
  }

  x
}

# Shared invariant checks for all quantified alpha objects. stop_fn controls
# which error class is thrown.
check_quantified_alpha_fields <- function(x, stop_fn) {
  check_alpha_fields(x, stop_fn)

  if (!inherits(x, "micropraxis_quantified_alpha")) {
    stop_fn("x must be a micropraxis_quantified_alpha object")
  }

  variances <- x$variances

  # Type checks --------------------------------------------------------------

  if (!is.numeric(variances)) {
    stop_fn("variances must be a numeric vector")
  }

  # Structure checks ---------------------------------------------------------

  if (length(variances) == 0) {
    stop_fn("variances must be non-empty")
  }

  if (is.null(names(variances))) {
    stop_fn("variances must be a named vector")
  }

  # Cross-field consistency checks -------------------------------------------

  if (length(x$values) != length(variances)) {
    stop_fn("values and variances must have the same length")
  }

  if (!identical(names(x$values), names(variances))) {
    stop_fn("names(values) must be identical to names(variances)")
  }

  x
}

# validate_* variants throw argument_error; used when constructing from
# user-supplied inputs. audit_* variants throw internal_error; used after
# package functions produce these objects.

validate_alpha <- function(x) {
  check_alpha_fields(x, stop_fn = stop_argument)
}

validate_quantified_alpha <- function(x) {
  check_quantified_alpha_fields(x, stop_fn = stop_argument)
}

audit_alpha <- function(x) {
  audit_object_version(x)
  check_alpha_fields(x, stop_fn = stop_internal)
  invisible(x)
}

audit_quantified_alpha <- function(x) {
  audit_object_version(x)
  check_quantified_alpha_fields(x, stop_fn = stop_internal)
  invisible(x)
}

#' Convert alpha diversity to a data frame
#'
#' Returns alpha diversity as a data frame with one row per sample, ready for
#' plotting (e.g., with ggplot2). Join it to sample data by the `sample_id`
#' column to annotate the plot. The `method` column records the diversity
#' index, so data frames from different indices can be stacked with [rbind()]
#' into one long table.
#'
#' @param x A `micropraxis_alpha` or `micropraxis_quantified_alpha` object, as
#'   returned by [shannon()].
#'
#' @param row.names Provide row names for the output data frame.
#'
#' @param ... Any additional arguments to this function are ignored.
#'
#' @return A data frame with these columns:
#'   \describe{
#'     \item{`sample_id`}{The sample ID.}
#'     \item{`method`}{The name of the diversity index, such as `"shannon"`.}
#'     \item{`value`}{The sample's alpha diversity.}
#'   }
#'   For a `micropraxis_quantified_alpha` object, there is also:
#'   \describe{
#'     \item{`variance`}{The variance of the sample's alpha diversity, from the
#'       `variances` field of `x`.}
#'   }
#'
#' @export
as.data.frame.micropraxis_alpha <- function(x, row.names = NULL, ...) {
  check_object_version(x, call = sys.call(-1L))
  result <- data.frame(
    sample_id = names(x$values),
    method = x$method,
    value = unname(x$values)
  )
  rownames(result) <- row.names

  result
}

#' @rdname as.data.frame.micropraxis_alpha
#' @export
as.data.frame.micropraxis_quantified_alpha <- function(
  x,
  row.names = NULL,
  ...
) {
  check_object_version(x, call = sys.call(-1L))
  result <- data.frame(
    sample_id = names(x$values),
    method = x$method,
    value = unname(x$values),
    variance = unname(x$variances)
  )
  rownames(result) <- row.names

  result
}
