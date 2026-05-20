# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `community_estimates` object constructor. Does no validation.
new_community_estimates <- function(
  community_estimate,
  replicates,
  method,
  mpd,
  provenance
) {
  structure(
    list(
      community_estimate = community_estimate,
      replicates = replicates,
      method = method,
      mpd = mpd,
      provenance = provenance
    ),
    class = c("micropraxis_community_estimates", "micropraxis")
  )
}

# Shared invariant checks for community_estimates objects. stop_fn controls which error
# class is thrown: stop_assertion (user context) or stop_internal (audit).
#
# This indirection is so we can show better error messages to users depending on
# context in which the error occurs.
check_community_estimates_fields <- function(x, stop_fn) {
  # TODO: actually check these
  # community_estimate <- x$community_estimate
  # replicates <- x$replicates

  method <- x$method
  mpd <- x$mpd
  provenance <- x$provenance

  # Type checks --------------------------------------------------------------

  # TODO: check the matrices/data frames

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

  # TODO: check that matrices have correct dimensions

  # Cross-field consistency checks -------------------------------------------

  # Stuff like this...
  # if (!identical(names(values), mpd$sample_ids)) {
  #   stop_fn("names(values) must be identical to mpd$sample_ids")
  # }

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
