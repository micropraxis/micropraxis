# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Extract or replace the community estimate matrix
#' @param x An object from which to extract a community estimate matrix.
#' @return A matrix of community estimates.
#' @export
community_estimate <- function(x) UseMethod("community_estimate")

#' @rdname community_estimate
#' @export
community_estimate.default <- function(x) {
  stop_dispatch(
    generic = "community_estimate",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname community_estimate
#' @export
community_estimate.micropraxis_community_estimates <- function(x) {
  check_object_version(x, call = "community_estimate")
  x$community_estimate
}
