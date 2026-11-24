#' Extract or replace replicates
#' @param x An object from which to extract replicates.
#' @return A list or matrix of replicate draws.
#' @export
replicates <- function(x) UseMethod("replicates")

#' @rdname replicates
#' @export
replicates.default <- function(x) {
  stop_dispatch(
    generic = "replicates",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname replicates
#' @export
replicates.micropraxis_community_estimates <- function(x) {
  check_object_version(x, call = "replicates")
  x$replicates
}
