# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Replace zeros with the pseudocount specified by `value`.
#'
#' @param x An `mvd` object.
#' @param value A numeric value with which any zeros in `counts` will be
#'   replaced.
#'
#' @export
#'
replace_zeros_pseudocount <- function(x, value) {
  validate_mvd(x)

  assert_data_type(x, allowed = "counts", call = "replace_zeros_pseudocount")
  assert_zeros_present(x, call = "replace_zeros_pseudocount")

  x$counts[x$counts == 0] <- value

  x <- add_step(
    x,
    step = "replace_zeros_pseudocount",
    args = list(value = value)
  )

  # TRUE: go through the access functions
  x$state$user_replaced_zeros <- TRUE

  audit_mvd(x)
}
