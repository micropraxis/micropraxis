# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `symmetric_dissimilarity` constructor. Does no validation.
new_symmetric_dissimilarity <- function(distances, method, mpd, provenance) {
  structure(
    list(
      distances = distances,
      method = method,
      mpd = mpd,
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
  distances <- x$distances
  method <- x$method
  mpd <- x$mpd
  provenance <- x$provenance

  # Type checks --------------------------------------------------------------

  if (!is.matrix(distances) || !is.numeric(distances)) {
    stop_fn("distances must be a numeric matrix")
  }

  if (!is.character(method) || length(method) != 1 || is.na(method)) {
    stop_fn("method must be a single non-NA character string")
  }

  if (!inherits(mpd, "micropraxis_mpd")) {
    stop_fn("mpd must be an micropraxis_mpd object")
  }

  if (!is.list(provenance)) {
    stop_fn("provenance must be a list")
  }

  # Structure checks ---------------------------------------------------------

  if (nrow(distances) == 0) {
    stop_fn("distances must be non-empty")
  }

  if (nrow(distances) != ncol(distances)) {
    stop_fn("distances must be a square matrix")
  }

  if (!all(diag(distances) == 0)) {
    stop_fn("diagonal of distances must be zero")
  }

  # Cross-field consistency checks -------------------------------------------

  if (!identical(rownames(distances), mpd$sample_ids)) {
    stop_fn("rownames(distances) must be identical to mpd$sample_ids")
  }

  if (!identical(colnames(distances), mpd$sample_ids)) {
    stop_fn("colnames(distances) must be identical to mpd$sample_ids")
  }

  x
}

# Shared invariant checks for symmetric_dissimilarity objects. Calls
# check_dissimilarity_fields and then additionally enforces symmetry.
check_symmetric_dissimilarity_fields <- function(x, stop_fn) {
  x <- check_dissimilarity_fields(x, stop_fn)

  if (!isTRUE(all.equal(x$distances, t(x$distances)))) {
    stop_fn("distances must be symmetric")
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
