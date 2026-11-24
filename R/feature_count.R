# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Return the number of features an object contains
#'
#' @param x The object from which to extract the feature count
#'
#' @return The number of features the object contains
#'
#' @export
#'
feature_count <- function(x) UseMethod("feature_count")

#' @rdname feature_count
#' @export
#'
feature_count.default <- function(x) {
  stop_dispatch(
    generic = "feature_count",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname feature_count
#' @export
#'
feature_count.micropraxis_dataset <- function(x) {
  check_object_version(x, call = "feature_count")
  ncol(counts(x))
}

#' @rdname feature_count
#' @export
#'
feature_count.micropraxis_community_estimates <- function(x) {
  check_object_version(x, call = "feature_count")
  ncol(community_estimate(x))
}
