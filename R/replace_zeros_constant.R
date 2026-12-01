# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# TODO: do I really want to enforce zeros present, or rather that zeros have not
# yet been replaced?

#' Replace zeros with a constant
#'
#' Replaces each zero count with `zero_replacement_value`. Nonzero counts are
#' left unchanged; the value is not added to them, as a pseudocount would be.
#'
#' @param x A micropraxis dataset.
#' @param zero_replacement_value A single positive finite number with which any
#'   zeros in `counts` will be replaced.
#'
#' @return The input dataset with zeros replaced in `counts` and a
#'   `"replace_zeros_constant"` step added to its provenance.
#'
#' @export
#'
replace_zeros_constant <- function(x, zero_replacement_value) {
  UseMethod("replace_zeros_constant")
}

#' @rdname replace_zeros_constant
#' @export
replace_zeros_constant.default <- function(x, zero_replacement_value) {
  stop_dispatch(
    generic = "replace_zeros_constant",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname replace_zeros_constant
#' @export
replace_zeros_constant.micropraxis_dataset <- function(
  x,
  zero_replacement_value
) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)

  assert_data_type(x, allowed = "counts", call = user_call)
  assert_zeros_present(x, call = user_call)

  # 0 is excluded because the zeros would be marked as replaced while still
  # present. Unchecked, a negative value would produce negative counts, TRUE
  # would be taken as 1, a vector would be recycled across the zeros, and NA
  # would only fail later in audit_dataset().
  if (
    !is.numeric(zero_replacement_value) ||
      length(zero_replacement_value) != 1 ||
      !is.finite(zero_replacement_value) ||
      zero_replacement_value <= 0
  ) {
    stop_assertion(
      "zero_replacement_value must be a single positive finite number",
      call = user_call
    )
  }

  x$counts[x$counts == 0] <- zero_replacement_value

  x <- add_step(
    x,
    step = "replace_zeros_constant",
    arguments = list(zero_replacement_value = zero_replacement_value),
    call = match.call()
  )

  # TRUE: go through the access functions
  state <- attr(x, "micropraxis_state", exact = TRUE)
  state$user_replaced_zeros <- TRUE
  attr(x, "micropraxis_state") <- state

  audit_dataset(x)
}
