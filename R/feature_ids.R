# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Extract or replace feature IDs
#' @param x An object from which to extract feature IDs.
#' @return A character vector of feature IDs.
#' @export
feature_ids <- function(x) UseMethod("feature_ids")

#' @rdname feature_ids
#' @export
feature_ids.default <- function(x) {
  stop_dispatch(
    generic = "feature_ids",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname feature_ids
#' @export
feature_ids.micropraxis_dataset <- function(x) {
  check_object_version(x, call = "feature_ids")
  attr(x, "micropraxis_feature_ids", exact = TRUE)
}

#' @rdname feature_ids
#' @export
feature_ids.micropraxis_community_estimates <- function(x) {
  check_object_version(x, call = "feature_ids")
  attr(x, "micropraxis_feature_ids", exact = TRUE)
}
