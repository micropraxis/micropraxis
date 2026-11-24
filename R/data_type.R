# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Extract data type
#' @param x An object from which to extract data type.
#' @return A data type
#' @export
data_type <- function(x) UseMethod("data_type")

#' @rdname data_type
#' @export
data_type.default <- function(x) {
  stop_dispatch(
    generic = "data_type",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname data_type
#' @export
data_type.micropraxis_community_estimates <- function(x) {
  check_object_version(x, call = "data_type")
  x$data_type
}

#' @rdname data_type
#' @export
data_type.micropraxis_dataset <- function(x) {
  check_object_version(x, call = "data_type")
  x$state$data_type
}

#' @rdname data_type
#' @export
data_type.micropraxis_state <- function(x) {
  check_object_version(x, call = "data_type")
  x$data_type
}


# Throws state error if x$state$data_type is not in `allowed`.
# Throws internal_error if x$state$data_type is NULL, which indicates
# the dataset was constructed without state initialisation.
assert_data_type <- function(x, allowed, call) {
  current <- data_type(x)

  if (is.null(current)) {
    stop_internal(
      sprintf(
        "data_type is NULL in '%s'; this is a bug in the package",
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
