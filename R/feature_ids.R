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
feature_ids.micropraxis_mpd <- function(x) x$feature_ids

#' @rdname feature_ids
#' @export
feature_ids.micropraxis_community_estimates <- function(x) {
  x$feature_ids
}


#' @rdname feature_ids
#' @param value A replacement character vector of feature IDs.
#' @export
`feature_ids<-` <- function(x, value) UseMethod("feature_ids<-")

#' @rdname feature_ids
#' @export
`feature_ids<-.default` <- function(x, value) {
  stop_dispatch(
    generic = "feature_ids<-",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname feature_ids
#' @export
`feature_ids<-.micropraxis_community_estimates` <- function(x, value) {
  x$feature_ids <- value
  x
}
