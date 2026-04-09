# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

# I'm still not sure whether "state" will be considered an internal class or
# not. I'm leaning towards not exposing it to the user.

# Internal state object constructor. Does no validation.
new_state <- function(data_type, zeros_absent, winsorized) {
  structure(
    list(
      data_type = data_type,
      # TODO: before, this was used to track if a zero replacement operation was
      # done. But that kind of messed up our state checking (as in calling CLR
      # on data with no zeros that had not been zero replaced was flagged as an
      # error when it shouldn't have been. Now, since this is purely a property
      # of the data, we could drop this field entirely from the state, and
      # provide a function to calculate it on demand.)
      zeros_absent = zeros_absent,
      winsorized = winsorized
    ),
    class = c("state", "microverse")
  )
}

check_state_fields <- function(x, stop_fn) {
  errors <- character(0)

  class_good <- inherits(x, c("state", "microverse"))
  if (!class_good) {
    errors <- append(errors, "state must be an object with class 'state'")
  }

  allowed_data_types <- c("counts", "proportions", "clr")
  data_type_good <- is.character(x$data_type) &&
    length(x$data_type) == 1 &&
    x$data_type %in% allowed_data_types
  if (!data_type_good) {
    errors <- append(
      errors,
      "data_type must be one of 'counts', 'proportions', 'clr'"
    )
  }

  # TODO: will be removing this field
  zeros_absent_good <- is.logical(x$zeros_absent) && length(x$zeros_absent) == 1
  if (!zeros_absent_good) {
    errors <- append(errors, "zeros_absent must be a logical scalar")
  }

  winsorized_good <- is.logical(x$winsorized) && length(x$winsorized) == 1
  if (!winsorized_good) {
    errors <- append(errors, "winsorized must be a logical scalar")
  }

  # Show users a semi-nice looking summary of all errors
  if (length(errors) > 0) {
    errors <- sapply(errors, function(error_message) {
      paste0("\n  - ", error_message)
    })
    error_message <- paste(errors, collapse = "")
    stop_fn(error_message)
  }

  x
}

# Called when constructing an state object from user-supplied inputs.
# Throws assertion_error on failure.
#
# TODO: will user ever be constructing state directly? E.g., we don't have a
# `state` constructor that is public. So is this function even needed?
validate_state <- function(x) {
  check_state_fields(x, stop_fn = stop_assertion)
}

# Called at the end of state-producing functions to verify the package produced
# a well-formed object. Throws internal_error on failure.
audit_state <- function(x) {
  check_state_fields(x, stop_fn = stop_internal)
}


# TODO: worth writing a comment or two about what "stop" is (ie the function)

# Throws state_error if x$state$data_type is not in `allowed`.
# Throws internal_error if x$state$data_type is NULL, which indicates
# the mvd was constructed without state initialisation.
assert_data_type <- function(x, allowed, call) {
  current <- x$state$data_type

  if (is.null(current)) {
    stop_internal(
      sprintf(
        "state$data_type is NULL in '%s'; this is a bug in the package",
        call
      )
    )
  }

  if (!current %in% allowed) {
    stop_state(
      message = sprintf(
        "cannot apply '%s': data_type is '%s', expected %s",
        call,
        current,
        paste(sprintf("'%s'", allowed), collapse = " or ")
      ),
      current = current,
      expected = allowed,
      call = call
    )
  }

  invisible(NULL)
}

# Throws state_error if x$state$zeros_absent is FALSE, i.e. zeros are present
# and have not been handled before an operation that requires it (e.g. clr).
# Throws internal_error if x$state$zeros_absent is NULL.
assert_zeros_absent <- function(x, call) {
  value <- x$state$zeros_absent

  if (is.null(value)) {
    stop_internal(
      sprintf(
        "state$zeros_absent is NULL in '%s'; this is a bug in the package",
        call
      )
    )
  }

  if (!isTRUE(value)) {
    stop_state(
      message = sprintf(
        paste0(
          "cannot apply '%s': zeros are present in the counts matrix; ",
          "call a zero replacing function before %s()"
        ),
        call,
        call
      ),
      current = "zeros_absent = FALSE",
      expected = "zeros_absent = TRUE",
      call = call
    )
  }

  invisible(NULL)
}

# Throws state_error if x$state$zeros_absent is TRUE, i.e. no zeros remain
# in the counts matrix and zero replacement is unnecessary.
# Throws internal_error if x$state$zeros_absent is NULL.
assert_zeros_present <- function(x, call) {
  value <- x$state$zeros_absent

  if (is.null(value)) {
    stop_internal(
      sprintf(
        "state$zeros_absent is NULL in '%s'; this is a bug in the package",
        call
      )
    )
  }

  if (isTRUE(value)) {
    stop_state(
      message = sprintf(
        paste0(
          "cannot apply '%s': no zeros remain in the counts matrix, ",
          "this call is unnecessary"
        ),
        call
      ),
      current = "zeros_absent = TRUE",
      expected = "zeros_absent = FALSE",
      call = call
    )
  }

  invisible(NULL)
}
