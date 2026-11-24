# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Return the number of samples an object contains
#'
#' @param x The object from which to extract the sample count
#'
#' @return The number of samples the object contains
#'
#' @export
#'
sample_count <- function(x) UseMethod("sample_count")

#' @rdname sample_count
#' @export
#'
sample_count.default <- function(x) {
  stop_dispatch(
    generic = "sample_count",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname sample_count
#' @export
#'
sample_count.micropraxis_dataset <- function(x) {
  check_object_version(x, call = "sample_count")
  nrow(counts(x))
}

#' @rdname sample_count
#' @export
#'
sample_count.micropraxis_community_estimates <- function(x) {
  check_object_version(x, call = "sample_count")
  nrow(community_estimate(x))
}
