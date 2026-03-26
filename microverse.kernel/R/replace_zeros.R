#' Replace zeros
#'
#' @export
#'
replace_zeros <- function(x, method, value) {
  # TODO: Check validaty of operation

  # TODO: Do the calculation

  # Update provenance
  x <- add_step(
    x,
    step = "replace_zeros",
    args = list(
      method = method,
      value = value
    )
  )

  # Return updated mvd object
  x
}
