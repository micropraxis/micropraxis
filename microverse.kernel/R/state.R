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

# Throws state_error if x$state$zeros_replaced is FALSE, i.e. zeros have not
# been explicitly handled before an operation that requires it (e.g. clr).
# Throws internal_error if x$state$zeros_replaced is NULL.
assert_zeros_replaced <- function(x, call) {
  value <- x$state$zeros_replaced

  if (is.null(value)) {
    stop_internal(
      sprintf(
        "state$zeros_replaced is NULL in '%s'; this is a bug in the package",
        call
      )
    )
  }

  if (!isTRUE(value)) {
    stop_state(
      message = sprintf(
        paste0(
          "cannot apply '%s': zeros have not been replaced; ",
          "call a zero replacing function before %s()"
        ),
        call,
        call
      ),
      current = "zeros_replaced = FALSE",
      expected = "zeros_replaced = TRUE",
      call = call
    )
  }

  invisible(NULL)
}

# Throws state_error if x$state$zeros_replaced is TRUE, i.e. a zero-
# replacement step has already been applied and cannot be applied again.
# Throws internal_error if x$state$zeros_replaced is NULL.
assert_zeros_not_replaced <- function(x, call) {
  value <- x$state$zeros_replaced

  if (is.null(value)) {
    stop_internal(
      sprintf(
        "state$zeros_replaced is NULL in '%s'; this is a bug in the package",
        call
      )
    )
  }

  if (isTRUE(value)) {
    stop_state(
      message = sprintf(
        paste0(
          "cannot apply '%s': zeros have already been replaced; ",
          "zero replacement cannot be applied more than once"
        ),
        call
      ),
      current = "zeros_replaced = TRUE",
      expected = "zeros_replaced = FALSE",
      call = call
    )
  }

  invisible(NULL)
}
