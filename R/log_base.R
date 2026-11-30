# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Get the logarithm base
#'
#' Returns the base used to create CLR-transformed data. Returns `NULL` when
#' the data are not CLR transformed.
#'
#' @param x A micropraxis dataset or community estimates.
#'
#' @return The CLR logarithm base, or `NULL` when the data are not CLR
#'   transformed.
#'
#' @export
log_base <- function(x) UseMethod("log_base")

#' @rdname log_base
#' @export
log_base.default <- function(x) {
  stop_dispatch(
    generic = "log_base",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname log_base
#' @export
log_base.micropraxis_dataset <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_state", exact = TRUE)$log_base
}

#' @rdname log_base
#' @export
log_base.micropraxis_community_estimates <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_log_base", exact = TRUE)
}
