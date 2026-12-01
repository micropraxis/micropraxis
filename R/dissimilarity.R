# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `dissimilarity` constructor. Does no validation.
new_dissimilarity <- function(
  values,
  method,
  provenance
) {
  new_micropraxis_object(
    list(
      values = values,
      method = method
    ),
    class = "micropraxis_dissimilarity",
    attributes = list(micropraxis_provenance = provenance)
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

# Shared invariant checks for all dissimilarity objects. stop_fn controls
# which error class is thrown.
check_dissimilarity_fields <- function(x, stop_fn) {
  if (!inherits(x, "micropraxis_dissimilarity")) {
    stop_fn("x must be a micropraxis_dissimilarity object")
  }

  values <- x$values
  method <- x$method
  provenance <- attr(x, "micropraxis_provenance", exact = TRUE)

  # Type checks --------------------------------------------------------------

  if (!is.matrix(values) || !is.numeric(values)) {
    stop_fn("values must be a numeric matrix")
  }

  if (!is.character(method) || length(method) != 1 || is.na(method)) {
    stop_fn("method must be a single non-NA character string")
  }

  if (!inherits(provenance, "micropraxis_provenance")) {
    stop_fn("provenance must be a micropraxis_provenance object")
  }

  # Structure checks ---------------------------------------------------------

  if (nrow(values) == 0) {
    stop_fn("values must be non-empty")
  }

  if (nrow(values) != ncol(values)) {
    stop_fn("values must be a square matrix")
  }

  # Checked before the comparisons below, which would be NA for NA values.
  if (!all(is.finite(values))) {
    stop_fn("values must contain only finite values")
  }

  if (any(values < 0)) {
    stop_fn("values must be non-negative")
  }

  if (!all(diag(values) == 0)) {
    stop_fn("diagonal of values must be zero")
  }

  # Cross-field consistency checks -------------------------------------------

  # Rows and columns are both the samples, so their names are the sample IDs.
  sample_ids <- rownames(values)
  if (!is.character(sample_ids) || anyNA(sample_ids)) {
    stop_fn("rownames(values) must be a non-NA character vector")
  }

  if (anyDuplicated(sample_ids) > 0) {
    stop_fn("rownames(values) must be unique")
  }

  if (!identical(colnames(values), sample_ids)) {
    stop_fn("colnames(values) must be identical to rownames(values)")
  }

  if (!isSymmetric(values)) {
    stop_fn("values must be symmetric")
  }

  x
}

# Shared invariant checks for all quantified_dissimilarity objects. stop_fn controls
# which error class is thrown.
check_quantified_dissimilarity_fields <- function(x, stop_fn) {
  check_dissimilarity_fields(x, stop_fn)

  if (!inherits(x, "micropraxis_quantified_dissimilarity")) {
    stop_fn("x must be a micropraxis_quantified_dissimilarity object")
  }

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

  # Checked before the comparisons below, which would be NA for NA values.
  if (!all(is.finite(variances))) {
    stop_fn("variances must contain only finite values")
  }

  if (any(variances < 0)) {
    stop_fn("variances must be non-negative")
  }

  if (!all(diag(variances) == 0)) {
    stop_fn("diagonal of variances must be zero")
  }

  # Cross-field consistency checks -------------------------------------------

  # Comparing dimnames also compares shape, since values was checked to have
  # the sample IDs as both row and column names.
  if (!identical(dimnames(variances), dimnames(x$values))) {
    stop_fn("variances must have the same dimnames as values")
  }

  x
}

# validate_* variants throw argument_error; used when constructing from
# user-supplied inputs. audit_* variants throw internal_error; used after
# package functions produce these objects.

validate_dissimilarity <- function(x) {
  check_dissimilarity_fields(x, stop_fn = stop_argument)
}

validate_quantified_dissimilarity <- function(x) {
  check_quantified_dissimilarity_fields(x, stop_fn = stop_argument)
}

audit_dissimilarity <- function(x) {
  audit_object_version(x)
  check_dissimilarity_fields(x, stop_fn = stop_internal)
}

audit_quantified_dissimilarity <- function(x) {
  audit_object_version(x)
  check_quantified_dissimilarity_fields(x, stop_fn = stop_internal)
}
