# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# TODO: do I really want to enforce zeros present, or rather that zeros have not
# yet been replaced?

#' Replace zeros with the pseudocount specified by `value`.
#'
#' @param x A micropraxis dataset.
#' @param value A single positive finite number with which any zeros in
#'   `counts` will be replaced.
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
replace_zeros_pseudocount.micropraxis_dataset <- function(x, value) {
  validate_dataset(x, call = sys.call(-1L))

  assert_data_type(x, allowed = "counts", call = "replace_zeros_pseudocount")
  assert_zeros_present(x, call = "replace_zeros_pseudocount")

  # 0 is excluded because the zeros would be marked as replaced while still
  # present. Unchecked, a negative value would produce negative counts, TRUE
  # would be taken as 1, a vector would be recycled across the zeros, and NA
  # would only fail later in audit_dataset().
  if (
    !is.numeric(value) ||
      length(value) != 1 ||
      !is.finite(value) ||
      value <= 0
  ) {
    stop_assertion(
      "value must be a single positive finite number",
      call = "replace_zeros_pseudocount"
    )
  }

  x$counts[x$counts == 0] <- value

  x <- add_step(
    x,
    step = "replace_zeros_pseudocount",
    arguments = list(value = value),
    call = match.call()
  )

  # TRUE: go through the access functions
  state <- attr(x, "micropraxis_state", exact = TRUE)
  state$user_replaced_zeros <- TRUE
  attr(x, "micropraxis_state") <- state

  audit_dataset(x)
}
