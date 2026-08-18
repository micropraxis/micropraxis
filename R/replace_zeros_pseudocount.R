# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# TODO: do I really want to enforce zeros present, or rather that zeros have not
# yet been replaced?

#' Replace zeros with the pseudocount specified by `value`.
#'
#' @param x An `mpd` object.
#' @param value A numeric value with which any zeros in `counts` will be
#'   replaced.
#'
#' @export
#'
replace_zeros_pseudocount <- function(x, value) {
  UseMethod("replace_zeros_pseudocount")
}

#' @rdname replace_zeros_pseudocount
#' @export
replace_zeros_pseudocount.default <- function(x, value) {
  stop_dispatch(
    generic = "replace_zeros_pseudocount",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname replace_zeros_pseudocount
#' @export
replace_zeros_pseudocount.micropraxis_mpd <- function(x, value) {
  validate_mpd(x)

  assert_data_type(x, allowed = "counts", call = "replace_zeros_pseudocount")
  assert_zeros_present(x, call = "replace_zeros_pseudocount")

  x$counts[x$counts == 0] <- value

  x <- add_step(
    x,
    step = "replace_zeros_pseudocount",
    args = list(value = value),
    call = match.call()
  )

  # TRUE: go through the access functions
  x$state$user_replaced_zeros <- TRUE

  audit_mpd(x)
}
