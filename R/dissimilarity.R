# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `dissimilarity` constructor. Does no validation.
new_dissimilarity <- function(
  values,
  method,
  provenance
) {
  new_micropraxis_object(
    list(
      values = values,
      method = method
    ),
    class = "micropraxis_dissimilarity",
    attributes = list(micropraxis_provenance = provenance)
  )
}

# Internal `dissimilarity` constructor. Does no validation.
new_quantified_dissimilarity <- function(
  values,
  variances,
  method,
  provenance
) {
  base <- new_dissimilarity(values, method, provenance)
  base$variances <- variances
  class(base) <- c("micropraxis_quantified_dissimilarity", class(base))
  base
}

# Shared invariant checks for all dissimilarity objects. stop_fn controls
# which error class is thrown.
check_dissimilarity_fields <- function(x, stop_fn) {
  if (!inherits(x, "micropraxis_dissimilarity")) {
    stop_fn("x must be a micropraxis_dissimilarity object")
  }

  values <- x$values
  method <- x$method
  provenance <- attr(x, "micropraxis_provenance", exact = TRUE)

  # Type checks --------------------------------------------------------------

  if (!is.matrix(values) || !is.numeric(values)) {
    stop_fn("values must be a numeric matrix")
  }

  if (!is.character(method) || length(method) != 1 || is.na(method)) {
    stop_fn("method must be a single non-NA character string")
  }

  if (!inherits(provenance, "micropraxis_provenance")) {
    stop_fn("provenance must be a micropraxis_provenance object")
  }

  # Structure checks ---------------------------------------------------------

  if (nrow(values) == 0) {
    stop_fn("values must be non-empty")
  }

  if (nrow(values) != ncol(values)) {
    stop_fn("values must be a square matrix")
  }

  # Checked before the comparisons below, which would be NA for NA values.
  if (!all(is.finite(values))) {
    stop_fn("values must contain only finite values")
  }

  if (any(values < 0)) {
    stop_fn("values must be non-negative")
  }

  if (!all(diag(values) == 0)) {
    stop_fn("diagonal of values must be zero")
  }

  # Cross-field consistency checks -------------------------------------------

  # Rows and columns are both the samples, so their names are the sample IDs.
  sample_ids <- rownames(values)
  if (!is.character(sample_ids) || anyNA(sample_ids)) {
    stop_fn("rownames(values) must be a non-NA character vector")
  }

  if (anyDuplicated(sample_ids) > 0) {
    stop_fn("rownames(values) must be unique")
  }

  if (!identical(colnames(values), sample_ids)) {
    stop_fn("colnames(values) must be identical to rownames(values)")
  }

  if (!isSymmetric(values)) {
    stop_fn("values must be symmetric")
  }

  x
}

# Shared invariant checks for all quantified_dissimilarity objects. stop_fn controls
# which error class is thrown.
check_quantified_dissimilarity_fields <- function(x, stop_fn) {
  check_dissimilarity_fields(x, stop_fn)

  if (!inherits(x, "micropraxis_quantified_dissimilarity")) {
    stop_fn("x must be a micropraxis_quantified_dissimilarity object")
  }

  variances <- x$variances

  # Type checks --------------------------------------------------------------

  if (!is.matrix(variances) || !is.numeric(variances)) {
    stop_fn("variances must be a numeric matrix")
  }

  # Structure checks ---------------------------------------------------------

  if (nrow(variances) == 0) {
    stop_fn("variances must be non-empty")
  }

  if (nrow(variances) != ncol(variances)) {
    stop_fn("variances must be a square matrix")
  }

  # Checked before the comparisons below, which would be NA for NA values.
  if (!all(is.finite(variances))) {
    stop_fn("variances must contain only finite values")
  }

  if (any(variances < 0)) {
    stop_fn("variances must be non-negative")
  }

  if (!all(diag(variances) == 0)) {
    stop_fn("diagonal of variances must be zero")
  }

  # Cross-field consistency checks -------------------------------------------

  # Comparing dimnames also compares shape, since values was checked to have
  # the sample IDs as both row and column names.
  if (!identical(dimnames(variances), dimnames(x$values))) {
    stop_fn("variances must have the same dimnames as values")
  }

  x
}

# validate_* variants throw argument_error; used when constructing from
# user-supplied inputs. audit_* variants throw internal_error; used after
# package functions produce these objects.

validate_dissimilarity <- function(x) {
  check_dissimilarity_fields(x, stop_fn = stop_argument)
}

validate_quantified_dissimilarity <- function(x) {
  check_quantified_dissimilarity_fields(x, stop_fn = stop_argument)
}

audit_dissimilarity <- function(x) {
  audit_object_version(x)
  check_dissimilarity_fields(x, stop_fn = stop_internal)
  invisible(x)
}

audit_quantified_dissimilarity <- function(x) {
  audit_object_version(x)
  check_quantified_dissimilarity_fields(x, stop_fn = stop_internal)
  invisible(x)
}

#' Convert dissimilarity to a data frame
#'
#' Returns dissimilarity as a data frame with one row per pair of distinct
#' samples, ready for plotting (e.g., with ggplot2). Each unordered pair
#' appears once, and a sample is never paired with itself, so that summaries
#' such as within-group and between-group distances count every pair exactly
#' once. Use the `values` field of `x` for the full matrix (e.g., for a
#' heatmap).
#'
#' To annotate the plot, join the data frame to sample data twice, once by
#' `sample_id_1` and once by `sample_id_2`. The `method` column records the
#' dissimilarity measure, so data frames from different measures can be
#' stacked with [rbind()] into one long table.
#'
#' @param x A `micropraxis_dissimilarity` or
#'   `micropraxis_quantified_dissimilarity` object, as returned by
#'   [aitchison_distance()].
#'
#' @param row.names Provide row names for the output data frame.
#'
#' @param ... Any additional arguments to this function are ignored.
#'
#' @return A data frame with these columns:
#'   \describe{
#'     \item{`sample_id_1`, `sample_id_2`}{The sample IDs of the pair.
#'       `sample_id_1` comes before `sample_id_2` in the sample order of `x`,
#'       and rows are ordered by `sample_id_1`, then by `sample_id_2`.}
#'     \item{`method`}{The name of the dissimilarity measure, such as
#'       `"aitchison"`.}
#'     \item{`value`}{The dissimilarity between the two samples.}
#'   }
#'   For a `micropraxis_quantified_dissimilarity` object, there is also:
#'   \describe{
#'     \item{`variance`}{The variance of the dissimilarity, from the
#'       `variances` field of `x`.}
#'   }
#'   With a single sample there are no pairs, so the data frame has no rows.
#'
#' @export
as.data.frame.micropraxis_dissimilarity <- function(x, row.names = NULL, ...) {
  check_object_version(x, call = sys.call(-1L))
  # The lower triangle in column-major order lists each pair once, ordered by
  # the column (first sample), then the row (second sample).
  pairs <- lower.tri(x$values)
  sample_ids <- rownames(x$values)
  result <- data.frame(
    sample_id_1 = sample_ids[col(x$values)[pairs]],
    sample_id_2 = sample_ids[row(x$values)[pairs]],
    # rep() rather than recycling, since recycling a length-one column fails
    # when there are no pairs.
    method = rep(x$method, sum(pairs)),
    value = x$values[pairs]
  )
  rownames(result) <- row.names

  result
}

#' @rdname as.data.frame.micropraxis_dissimilarity
#' @export
as.data.frame.micropraxis_quantified_dissimilarity <- function(
  x,
  row.names = NULL,
  ...
) {
  check_object_version(x, call = sys.call(-1L))
  # See as.data.frame.micropraxis_dissimilarity() for the pair order and the
  # use of rep().
  pairs <- lower.tri(x$values)
  sample_ids <- rownames(x$values)
  result <- data.frame(
    sample_id_1 = sample_ids[col(x$values)[pairs]],
    sample_id_2 = sample_ids[row(x$values)[pairs]],
    method = rep(x$method, sum(pairs)),
    value = x$values[pairs],
    variance = x$variances[pairs]
  )
  rownames(result) <- row.names

  result
}
