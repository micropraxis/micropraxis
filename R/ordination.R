# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `ordination` object constructor. Does no validation.
new_ordination <- function(
  values,
  variances,
  provenance
) {
  structure(
    list(
      values = values,
      variances = variances,
      provenance = provenance
    ),
    class = c("micropraxis_ordination", "micropraxis")
  )
}

# Shared invariant checks for ordination objects. stop_fn controls which error
# class is thrown: stop_assertion (user context) or stop_internal (audit).
#
# This indirection is so we can show better error messages to users depending on
# context in which the error occurs.
check_ordination_fields <- function(x, stop_fn) {
  # TODO!
  x
}

# Called when constructing an ordination object from user-supplied inputs.
# Throws assertion_error on failure.
validate_ordination <- function(x) {
  check_ordination_fields(x, stop_fn = stop_assertion)
}

# Called at the end of ordination-producing functions (e.g. shannon) to verify
# the package produced a well-formed object. Throws internal_error on failure.
audit_ordination <- function(x) {
  check_ordination_fields(x, stop_fn = stop_internal)
}
