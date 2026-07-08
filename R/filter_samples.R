#' Filter samples
#'
#' @param x An object
#'
#' @param where A logical vector or predicate function used to filter samples
#'
#' @export
#'
filter_samples <- function(x, where) UseMethod("filter_samples")

#' @rdname filter_samples
#' @export
#'
filter_samples.default <- function(x, where) {
  stop_dispatch(
    generic = "filter_samples",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}


#' @rdname filter_samples
#' @export
#'
filter_samples.micropraxis_mpd <- function(x, where) {
  validate_mpd(x)

  # TODO: assert data type, and other restrictions

  where_expression <- substitute(where)
  nsamples <- nrow(counts(x))

  if (is.function(where)) {
    where <- apply(counts(x), 1, where)
  }

  if (!is.vector(where)) {
    stop_assertion("'where' must evaluate to a logical vector")
  }

  if (!is.logical(where)) {
    stop_assertion("'where' must evaluate to a logical vector")
  }

  # Explicitly convert NA to FALSE before we check the all true all false edge cases.
  where[is.na(where)] <- FALSE

  if (length(where) != nsamples) {
    stop_assertion("'where' must be the same length as the number of samples")
  }

  if (all(where == FALSE)) {
    stop_assertion(
      "'where' must not be all FALSE (you're not allowed to filter out all samples)"
    )
  }

  if (all(where == TRUE)) {
    warn_micropraxis(
      "'where' should not be all TRUE (you wanted to filter samples, but didn't actually filter any)"
    )
  }

  filtered_counts <- counts(x)[where, , drop = FALSE]

  if (any(colSums(filtered_counts) == 0)) {
    feature_ids <- colnames(filtered_counts)[colSums(filtered_counts) == 0]

    features_with_zero_counts <- paste0(
      "feature_ids: ",
      paste(feature_ids, collapse = ", ")
    )

    message <- paste0(
      "some features in have zero counts after filtering (you should filter out these features)",
      "\n",
      features_with_zero_counts
    )

    warn_micropraxis(message)
  }

  filtered_x <- x
  filtered_x$counts <- filtered_counts

  if (!is.null(sample_data(x))) {
    filtered_sample_data <- sample_data(x)[where, , drop = FALSE]
    filtered_x$sample_data <- filtered_sample_data
  }

  if (is.null(rownames(filtered_counts))) {
    stop_internal("filtered_counts had no rownames")
  }

  filtered_x$sample_ids <- rownames(filtered_counts)

  # TODO: provenance

  filtered_x |> audit_mpd()
}
