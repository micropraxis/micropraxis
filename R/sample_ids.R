# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Extract or replace sample IDs
#' @param x An object from which to extract sample IDs.
#' @return A character vector of sample IDs.
#' @export
sample_ids <- function(x) UseMethod("sample_ids")

#' @rdname sample_ids
#' @export
sample_ids.default <- function(x) {
  stop_dispatch(
    generic = "sample_ids",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname sample_ids
#' @export
sample_ids.micropraxis_mpd <- function(x) x$sample_ids

#' @rdname sample_ids
#' @export
sample_ids.micropraxis_community_estimates <- function(x) {
  x$sample_ids
}


#' @rdname sample_ids
#' @param value A replacement character vector of sample IDs.
#' @export
`sample_ids<-` <- function(x, value) UseMethod("sample_ids<-")

#' @rdname sample_ids
#' @export
`sample_ids<-.default` <- function(x, value) {
  stop_dispatch(
    generic = "sample_ids<-",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname sample_ids
#' @export
`sample_ids<-.micropraxis_community_estimates` <- function(x, value) {
  x$sample_ids <- value
  x
}
