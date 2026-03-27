# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

# Internal `symmetric_dissimilarity` constructor. Does no validation.
new_symmetric_dissimilarity <- function(distances, method, mvd, provenance) {
  structure(
    list(
      distances = distances,
      method = method,
      mvd = mvd,
      provenance = provenance
    ),
    class = c("symmetric_dissimilarity", "dissimilarity", "microverse")
  )
}

# TODO: in the error messages, switch distance to dissimilarity

# Shared invariants for all dissimilarity objects. Called by
# validate_symmetric_dissimilarity and, once implemented,
# validate_asymmetric_dissimilarity.
validate_dissimilarity <- function(x) {
  distances <- x$distances
  method <- x$method
  mvd <- x$mvd
  provenance <- x$provenance

  # Type checks --------------------------------------------------------------

  if (!is.matrix(distances) || !is.numeric(distances)) {
    stop("distances must be a numeric matrix")
  }

  if (!is.character(method) || length(method) != 1 || is.na(method)) {
    stop("method must be a single non-NA character string")
  }

  if (!inherits(mvd, "mvd")) {
    stop("mvd must be an mvd object")
  }

  if (!is.list(provenance)) {
    stop("provenance must be a list")
  }

  # Structure checks ---------------------------------------------------------

  if (nrow(distances) == 0) {
    stop("distances must be non-empty")
  }

  if (nrow(distances) != ncol(distances)) {
    stop("distances must be a square matrix")
  }

  if (!all(diag(distances) == 0)) {
    stop("diagonal of distances must be zero")
  }

  # Cross-field consistency checks -------------------------------------------

  if (!identical(rownames(distances), mvd$sample_ids)) {
    stop("rownames(distances) must be identical to mvd$sample_ids")
  }

  if (!identical(colnames(distances), mvd$sample_ids)) {
    stop("colnames(distances) must be identical to mvd$sample_ids")
  }

  x
}

# Validates a `symmetric_dissimilarity` object. Calls validate_dissimilarity
# for shared invariants, then enforces symmetry.
validate_symmetric_dissimilarity <- function(x) {
  x <- validate_dissimilarity(x)

  # Symmetry check -----------------------------------------------------------

  # all.equal handles a bit of wiggle in the floating point comparisons
  if (!isTRUE(all.equal(x$distances, t(x$distances)))) {
    stop("distances must be symmetric")
  }

  x
}
