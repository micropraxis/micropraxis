# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

# Internal `alpha` object constructor. Does no validation.
new_alpha <- function(values, method, mvd, provenance) {
  structure(
    list(
      values = values,
      method = method,
      mvd = mvd,
      provenance = provenance
    ),
    class = c("alpha", "microverse")
  )
}

# Validates that the data conforms to expectations of a valid `alpha` object.
validate_alpha <- function(x) {
  values <- x$values
  method <- x$method
  mvd <- x$mvd
  provenance <- x$provenance

  # Type checks --------------------------------------------------------------

  if (!is.numeric(values)) {
    stop("values must be a numeric vector")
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

  if (length(values) == 0) {
    stop("values must be non-empty")
  }

  if (is.null(names(values))) {
    stop("values must be a named vector")
  }

  # Cross-field consistency checks -------------------------------------------

  if (!identical(names(values), mvd$sample_ids)) {
    stop("names(values) must be identical to mvd$sample_ids")
  }

  x
}
