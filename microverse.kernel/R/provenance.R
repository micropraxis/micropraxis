#' @keywords internal
add_step <- function(x, step, args = list()) {
  x$provenance <- append(
    x$provenance,
    list(list(step = step, args = args))
  )

  x
}
