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

#' Extract sample data
#' @param x An object from which to extract sample data.
#' @return A data frame of sample metadata.
#' @export
sample_data <- function(x) UseMethod("sample_data")

#' Extract taxonomy
#' @param x An object from which to extract taxonomy.
#' @return A taxonomy table.
#' @export
taxonomy <- function(x) UseMethod("taxonomy")

#' Extract sample IDs
#' @param x An object from which to extract sample IDs.
#' @return A character vector of sample IDs.
#' @export
sample_ids <- function(x) UseMethod("sample_ids")
