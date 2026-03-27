# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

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
