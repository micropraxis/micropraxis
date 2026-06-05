#' Extract or replace the community estimate matrix
#' @param x An object from which to extract a community estimate matrix.
#' @return A matrix of community estimates.
#' @export
community_estimate <- function(x) UseMethod("community_estimate")

#' @rdname community_estimate
#' @param value A replacement matrix.
#' @export
`community_estimate<-` <- function(x, value) UseMethod("community_estimate<-")

#' Extract counts matrix
#' @param x An object from which to extract a counts matrix.
#' @return A counts matrix.
#' @export
counts <- function(x) UseMethod("counts")

#' Extract feature IDs
#' @param x An object from which to extract feature IDs.
#' @return A character vector of feature IDs.
#' @export
feature_ids <- function(x) UseMethod("feature_ids")

#' Extract or replace the method name
#' @param x An object from which to extract a method name.
#' @return A single character string naming the estimation method.
#' @export
method <- function(x) UseMethod("method")

#' @rdname method
#' @param value A single character string.
#' @export
`method<-` <- function(x, value) UseMethod("method<-")

#' Extract or replace provenance metadata
#' @param x An object from which to extract provenance.
#' @return A list of provenance metadata.
#' @export
provenance <- function(x) UseMethod("provenance")

#' @rdname provenance
#' @param value A replacement provenance list.
#' @export
`provenance<-` <- function(x, value) UseMethod("provenance<-")

#' Extract or replace replicates
#' @param x An object from which to extract replicates.
#' @return A list or matrix of replicate draws.
#' @export
replicates <- function(x) UseMethod("replicates")

#' @rdname replicates
#' @param value Replacement replicates.
#' @export
`replicates<-` <- function(x, value) UseMethod("replicates<-")

#' Extract sample data
#' @param x An object from which to extract sample data.
#' @return A data frame of sample metadata.
#' @export
sample_data <- function(x) UseMethod("sample_data")

#' Extract sample IDs
#' @param x An object from which to extract sample IDs.
#' @return A character vector of sample IDs.
#' @export
sample_ids <- function(x) UseMethod("sample_ids")

#' Extract taxonomy
#' @param x An object from which to extract taxonomy.
#' @return A taxonomy table.
#' @export
taxonomy <- function(x) UseMethod("taxonomy")
