# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Extract data type
#'
#' Returns the kind of values an object currently holds. Functions that need
#' a particular kind of data, such as [pca()] or [shannon()], check it and
#' refuse other data types with a `micropraxis_state_error` (see
#' [micropraxis_conditions]).
#'
#' @param x A micropraxis dataset or community estimates.
#'
#' @return A single string, one of:
#'   \describe{
#'     \item{`"counts"`}{Counts, as made by [micropraxis()]. Zero replacement,
#'       such as [replace_zeros_pseudocount()], keeps this data type even
#'       though the values may no longer be whole numbers.}
#'     \item{`"proportions"`}{Proportions that sum to one within each sample,
#'       as made by [divnet_community_estimates()].}
#'     \item{`"clr"`}{CLR-transformed values, as made by [clr()]. See
#'       [log_base()] for the logarithm base.}
#'   }
#'   A dataset starts as `"counts"` and community estimates start as
#'   `"proportions"`; either becomes `"clr"` after [clr()].
#'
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
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_data_type", exact = TRUE)
}

#' @rdname data_type
#' @export
data_type.micropraxis_dataset <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_state", exact = TRUE)$data_type
}


# Throws state error if data_type(x) is not in `allowed`.
# Throws internal_error if data_type(x) is NULL, which indicates
# the dataset was constructed without state initialisation.
assert_data_type <- function(x, allowed, call) {
  current <- data_type(x)

  if (is.null(current)) {
    stop_internal(
      sprintf(
        "data_type is NULL in '%s'; this is a bug in the package",
        called_function_name(call)
      ),
      call = call
    )
  }

  if (!current %in% allowed) {
    stop_state(
      message = sprintf(
        "cannot apply '%s': data_type is '%s', expected %s",
        called_function_name(call),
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
