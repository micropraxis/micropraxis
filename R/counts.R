#' Extract or replace the counts matrix
#' @param x An object from which to extract a counts matrix.
#' @return A counts matrix.
#' @export
counts <- function(x) UseMethod("counts")

#' @rdname counts
#' @export
counts.default <- function(x) {
  stop_dispatch(
    generic = "counts",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname counts
#' @export
counts.micropraxis_dataset <- function(x) {
  check_object_version(x, call = "counts")
  x$counts
}
