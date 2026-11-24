#' Extract or replace sample data
#' @param x An object from which to extract sample data.
#' @return A data frame of sample metadata.
#' @export
sample_data <- function(x) UseMethod("sample_data")

#' @rdname sample_data
#' @export
sample_data.default <- function(x) {
  stop_dispatch(
    generic = "sample_data",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname sample_data
#' @export
sample_data.micropraxis_dataset <- function(x) {
  check_object_version(x, call = "sample_data")
  x$sample_data
}

#' @rdname sample_data
#' @export
sample_data.micropraxis_community_estimates <- function(x) {
  check_object_version(x, call = "sample_data")
  x$sample_data
}
