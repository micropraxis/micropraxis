# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `symmetric_dissimilarity` constructor. Does no validation.
new_symmetric_dissimilarity <- function(
  values,
  variances,
  method,
  mpd,
  provenance
) {
  structure(
    list(
      values = values,
      variances = variances,
      method = method,
      provenance = provenance
    ),
    class = c(
      "micropraxis_symmetric_dissimilarity",
      "micropraxis_dissimilarity",
      "micropraxis"
    )
  )
}

# TODO: in the error messages, switch distance to dissimilarity

# Shared invariant checks for all dissimilarity objects. stop_fn controls
# which error class is thrown.
check_dissimilarity_fields <- function(x, stop_fn) {
  values <- x$values
  variances <- x$variances
  method <- x$method
  provenance <- x$provenance

  # Type checks --------------------------------------------------------------

  if (!is.matrix(values) || !is.numeric(values)) {
    stop_fn("values must be a numeric matrix")
  }

  if (!is.matrix(values) || !is.numeric(variances)) {
    stop_fn("variances must be a numeric matrix")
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

# Shared invariant checks for symmetric_dissimilarity objects. Calls
# check_dissimilarity_fields and then additionally enforces symmetry.
check_symmetric_dissimilarity_fields <- function(x, stop_fn) {
  x <- check_dissimilarity_fields(x, stop_fn)

  # TODO: will these break on little floating point errors?

  if (!isTRUE(all.equal(x$values, t(x$values)))) {
    stop_fn("values must be symmetric")
  }

  if (!isTRUE(all.equal(x$variances, t(x$variances)))) {
    stop_fn("variances must be symmetric")
  }

  x
}

# validate_* variants throw assertion_error; used when constructing from
# user-supplied inputs. audit_* variants throw internal_error; used after
# package functions produce these objects.

validate_dissimilarity <- function(x) {
  check_dissimilarity_fields(x, stop_fn = stop_assertion)
}

audit_dissimilarity <- function(x) {
  check_dissimilarity_fields(x, stop_fn = stop_internal)
}

validate_symmetric_dissimilarity <- function(x) {
  check_symmetric_dissimilarity_fields(x, stop_fn = stop_assertion)
}

audit_symmetric_dissimilarity <- function(x) {
  check_symmetric_dissimilarity_fields(x, stop_fn = stop_internal)
}
