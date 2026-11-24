#' Extract or replace taxonomy
#' @param x An object from which to extract taxonomy.
#' @return A taxonomy table.
#' @export
taxonomy <- function(x) UseMethod("taxonomy")

#' @rdname taxonomy
#' @export
taxonomy.default <- function(x) {
  stop_dispatch(
    generic = "taxonomy",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname taxonomy
#' @export
taxonomy.micropraxis_dataset <- function(x) x$taxonomy
