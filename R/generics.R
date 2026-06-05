#' Extract or replace the community estimate matrix
#' @param x An object from which to extract a community estimate matrix.
#' @return A matrix of community estimates.
#' @export
community_estimate <- function(x) UseMethod("community_estimate")

#' @rdname community_estimate
#' @export
community_estimate.default <- function(x) {
  stop_dispatch(
    generic = "community_estimate",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname community_estimate
#' @param value A replacement matrix.
#' @export
`community_estimate<-` <- function(x, value) UseMethod("community_estimate<-")

#' @rdname community_estimate
#' @export
`community_estimate<-.default` <- function(x, value) {
  stop_dispatch(
    generic = "community_estimate<-",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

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
#' @param value A replacement counts matrix.
#' @export
`counts<-` <- function(x, value) UseMethod("counts<-")

#' @rdname counts
#' @export
`counts<-.default` <- function(x, value) {
  stop_dispatch(
    generic = "counts<-",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' Extract or replace feature IDs
#' @param x An object from which to extract feature IDs.
#' @return A character vector of feature IDs.
#' @export
feature_ids <- function(x) UseMethod("feature_ids")

#' @rdname feature_ids
#' @export
feature_ids.default <- function(x) {
  stop_dispatch(
    generic = "feature_ids",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname feature_ids
#' @param value A replacement character vector of feature IDs.
#' @export
`feature_ids<-` <- function(x, value) UseMethod("feature_ids<-")

#' @rdname feature_ids
#' @export
`feature_ids<-.default` <- function(x, value) {
  stop_dispatch(
    generic = "feature_ids<-",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' Extract or replace the method name
#' @param x An object from which to extract a method name.
#' @return A single character string naming the estimation method.
#' @export
method <- function(x) UseMethod("method")

#' @rdname method
#' @export
method.default <- function(x) {
  stop_dispatch(
    generic = "method",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname method
#' @param value A single character string.
#' @export
`method<-` <- function(x, value) UseMethod("method<-")

#' @rdname method
#' @export
`method<-.default` <- function(x, value) {
  stop_dispatch(
    generic = "method<-",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' Extract or replace provenance metadata
#' @param x An object from which to extract provenance.
#' @return A list of provenance metadata.
#' @export
provenance <- function(x) UseMethod("provenance")

#' @rdname provenance
#' @export
provenance.default <- function(x) {
  stop_dispatch(
    generic = "provenance",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname provenance
#' @param value A replacement provenance list.
#' @export
`provenance<-` <- function(x, value) UseMethod("provenance<-")

#' @rdname provenance
#' @export
`provenance<-.default` <- function(x, value) {
  stop_dispatch(
    generic = "provenance<-",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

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
#' @param value Replacement replicates.
#' @export
`replicates<-` <- function(x, value) UseMethod("replicates<-")

#' @rdname replicates
#' @export
`replicates<-.default` <- function(x, value) {
  stop_dispatch(
    generic = "replicates<-",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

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
#' @param value A replacement data frame of sample metadata.
#' @export
`sample_data<-` <- function(x, value) UseMethod("sample_data<-")

#' @rdname sample_data
#' @export
`sample_data<-.default` <- function(x, value) {
  stop_dispatch(
    generic = "sample_data<-",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' Extract or replace sample IDs
#' @param x An object from which to extract sample IDs.
#' @return A character vector of sample IDs.
#' @export
sample_ids <- function(x) UseMethod("sample_ids")

#' @rdname sample_ids
#' @export
sample_ids.default <- function(x) {
  stop_dispatch(
    generic = "sample_ids",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname sample_ids
#' @param value A replacement character vector of sample IDs.
#' @export
`sample_ids<-` <- function(x, value) UseMethod("sample_ids<-")

#' @rdname sample_ids
#' @export
`sample_ids<-.default` <- function(x, value) {
  stop_dispatch(
    generic = "sample_ids<-",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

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
#' @param value A replacement taxonomy table.
#' @export
`taxonomy<-` <- function(x, value) UseMethod("taxonomy<-")

#' @rdname taxonomy
#' @export
`taxonomy<-.default` <- function(x, value) {
  stop_dispatch(
    generic = "taxonomy<-",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}
