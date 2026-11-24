# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Return the number of variables in an object's sample data
#'
#' @param x The object from which to extract the variable count
#'
#' @return The number of variables in the object's sample data
#'
#' @export
#'
variable_count <- function(x) UseMethod("variable_count")

#' @rdname variable_count
#' @export
#'
variable_count.default <- function(x) {
  stop_dispatch(
    generic = "variable_count",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname variable_count
#' @export
#'
variable_count.micropraxis_dataset <- function(x) {
  check_object_version(x, call = "variable_count")
  ncol(sample_data(x))
}

#' @rdname variable_count
#' @export
#'
variable_count.micropraxis_community_estimates <- function(x) {
  check_object_version(x, call = "variable_count")
  ncol(sample_data(x))
}
