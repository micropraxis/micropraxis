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
sample_ids.micropraxis_dataset <- function(x) {
  check_object_version(x, call = "sample_ids")
  attr(x, "micropraxis_sample_ids", exact = TRUE)
}

#' @rdname sample_ids
#' @export
sample_ids.micropraxis_community_estimates <- function(x) {
  check_object_version(x, call = "sample_ids")
  attr(x, "micropraxis_sample_ids", exact = TRUE)
}
