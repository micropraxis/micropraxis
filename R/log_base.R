# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# The logarithm base clr() used, or NULL when the data are not CLR transformed.
#
# Internal on purpose: it is read for change-of-base calculations (linda()).
# Users who need the base, for example to report it, read it from provenance,
# which records it with the step that used it.
log_base <- function(x) UseMethod("log_base")

#' @exportS3Method log_base default
#' @noRd
log_base.default <- function(x) {
  stop_dispatch(
    generic = "log_base",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @exportS3Method log_base micropraxis_dataset
#' @noRd
log_base.micropraxis_dataset <- function(x) {
  check_object_version(x)
  attr(x, "micropraxis_state", exact = TRUE)$log_base
}

#' @exportS3Method log_base micropraxis_community_estimates
#' @noRd
log_base.micropraxis_community_estimates <- function(x) {
  check_object_version(x)
  attr(x, "micropraxis_log_base", exact = TRUE)
}
