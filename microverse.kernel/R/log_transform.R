#' CLR transform
#'
#' @export
#'
clr <- function(x) {
  # TODO: Check validaty of operation

  # TODO: Do the calculation

  # Update provenance
  x <- add_step(x, step = "clr")

  x
}
