# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# TODO: many checks needed here

new_dissimilarity <- function(
  values,
  method,
  provenance
) {
  structure(
    list(
      values = values,
      method = method,
      provenance = provenance
    ),
    class = c(
      "micropraxis_dissimilarity",
      "micropraxis"
    )
  )
}

# Internal `dissimilarity` constructor. Does no validation.
new_quantified_dissimilarity <- function(
  values,
  variances,
  method,
  provenance
) {
  base <- new_dissimilarity(values, method, provenance)
  base$variances <- variances
  class(base) <- c("micropraxis_quantified_dissimilarity", class(base))
  base
}

#' Test whether an object is a dissimilarity object.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_dissimilarity <- function(x) inherits(x, "micropraxis_dissimilarity")

#' Test whether an object is a quantified dissimilarity object.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_quantified_dissimilarity <- function(x) {
  inherits(x, "micropraxis_quantified_dissimilarity")
}

# Shared invariant checks for all dissimilarity objects. stop_fn controls
# which error class is thrown.
check_dissimilarity_fields <- function(x, stop_fn) {
  values <- x$values
  method <- x$method
  provenance <- x$provenance

  # Type checks --------------------------------------------------------------

  if (!is.matrix(values) || !is.numeric(values)) {
    stop_fn("values must be a numeric matrix")
  }

  if (!is.character(method) || length(method) != 1 || is.na(method)) {
    stop_fn("method must be a single non-NA character string")
  }

  if (!is.list(provenance)) {
    stop_fn("provenance must be a list")
  }

  # Structure checks ---------------------------------------------------------

  if (nrow(values) == 0) {
    stop_fn("values must be non-empty")
  }

  if (nrow(values) != ncol(values)) {
    stop_fn("values must be a square matrix")
  }

  if (!all(diag(values) == 0)) {
    stop_fn("diagonal of values must be zero")
  }

  # Cross-field consistency checks -------------------------------------------

  # TODO

  x
}

# Shared invariant checks for all quantified_dissimilarity objects. stop_fn controls
# which error class is thrown.
check_quantified_dissimilarity_fields <- function(x, stop_fn) {
  check_dissimilarity_fields(x, stop_fn)

  variances <- x$variances

  # Type checks --------------------------------------------------------------

  if (!is.matrix(variances) || !is.numeric(variances)) {
    stop_fn("variances must be a numeric matrix")
  }

  # Structure checks ---------------------------------------------------------

  if (nrow(variances) == 0) {
    stop_fn("variances must be non-empty")
  }

  if (nrow(variances) != ncol(variances)) {
    stop_fn("variances must be a square matrix")
  }

  if (!all(diag(variances) == 0)) {
    stop_fn("diagonal of variances must be zero")
  }

  # Cross-field consistency checks -------------------------------------------

  # TODO

  x
}

# validate_* variants throw assertion_error; used when constructing from
# user-supplied inputs. audit_* variants throw internal_error; used after
# package functions produce these objects.

validate_dissimilarity <- function(x) {
  check_dissimilarity_fields(x, stop_fn = stop_assertion)
}

validate_quantified_dissimilarity <- function(x) {
  check_quantified_dissimilarity_fields(x, stop_fn = stop_assertion)
}

audit_dissimilarity <- function(x) {
  check_dissimilarity_fields(x, stop_fn = stop_internal)
}

audit_quantified_dissimilarity <- function(x) {
  check_quantified_dissimilarity_fields(x, stop_fn = stop_internal)
}
