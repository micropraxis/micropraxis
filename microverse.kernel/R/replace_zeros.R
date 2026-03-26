#' Replace zeros with the pseudocount specified by `value`.
#'
#' @export
#'
replace_zeros_pseudocount <- function(x, value) {
  # TODO: Check validaty of operation
  # TODO: ensure value is numeric ... any numeric will keep storage mode as double.

  x$counts[x$counts == 0] <- value

  # Update provenance
  x <- add_step(
    x,
    step = "replace_zeros_pseudocount",
    args = list(
      value = value
    )
  )

  # Return updated mvd object
  validate_mvd(x)
}
