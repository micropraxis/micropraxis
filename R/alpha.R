# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `alpha` object constructor. Does no validation.
new_alpha <- function(values, method, mpd, provenance) {
  structure(
    list(
      values = values,
      method = method,
      mpd = mpd,
      provenance = provenance
    ),
    class = c("micropraxis_alpha", "micropraxis")
  )
}

# Shared invariant checks for alpha objects. stop_fn controls which error
# class is thrown: stop_assertion (user context) or stop_internal (audit).
#
# This indirection is so we can show better error messages to users depending on
# context in which the error occurs.
check_alpha_fields <- function(x, stop_fn) {
  values <- x$values
  method <- x$method
  mpd <- x$mpd
  provenance <- x$provenance

  # Type checks --------------------------------------------------------------

  if (!is.numeric(values)) {
    stop_fn("values must be a numeric vector")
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

  if (length(values) == 0) {
    stop_fn("values must be non-empty")
  }

  if (is.null(names(values))) {
    stop_fn("values must be a named vector")
  }

  # Cross-field consistency checks -------------------------------------------

  if (!identical(names(values), mpd$sample_ids)) {
    stop_fn("names(values) must be identical to mpd$sample_ids")
  }

  x
}

# Called when constructing an alpha object from user-supplied inputs.
# Throws assertion_error on failure.
validate_alpha <- function(x) {
  check_alpha_fields(x, stop_fn = stop_assertion)
}

# Called at the end of alpha-producing functions (e.g. shannon) to verify
# the package produced a well-formed object. Throws internal_error on failure.
audit_alpha <- function(x) {
  check_alpha_fields(x, stop_fn = stop_internal)
}
