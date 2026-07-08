#' Filter Features
#'
#' @param x An object
#'
#' @param where A logical vector or predicate function used to filter features
#'
#' @export
#'
filter_features <- function(x, where) UseMethod("filter_features")

#' @rdname filter_features
#' @export
#'
filter_features.default <- function(x, where) {
  stop_dispatch(
    generic = "filter_features",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}


#' @rdname filter_features
#' @export
#'
filter_features.micropraxis_mpd <- function(x, where) {
  validate_mpd(x)

  # TODO: assert data type, and other restrictions

  where_expression <- substitute(where)
  nfeatures <- ncol(counts(x))

  if (is.function(where)) {
    where <- apply(counts(x), 2, where)
  }

  if (!is.vector(where)) {
    stop_assertion("'where' must evaluate to a logical vector")
  }

  if (!is.logical(where)) {
    stop_assertion("'where' must evaluate to a logical vector")
  }

  # Explicitly convert NA to FALSE before we check the all true all false edge cases.
  where[is.na(where)] <- FALSE

  if (length(where) != nfeatures) {
    stop_assertion("'where' must be the same length as the number of features")
  }

  if (all(where == FALSE)) {
    stop_assertion(
      "'where' must not be all FALSE (you're not allowed to filter out all features)"
    )
  }

  if (all(where == TRUE)) {
    warn_micropraxis(
      "'where' should not be all TRUE (you wanted to filter features, but didn't actually filter any)"
    )
  }

  filtered_counts <- counts(x)[, where, drop = FALSE]

  if (any(rowSums(filtered_counts) == 0)) {
    sample_ids <- rownames(filtered_counts)[rowSums(filtered_counts) == 0]

    samples_with_zero_counts <- paste0(
      "sample_ids: ",
      paste(sample_ids, collapse = ", ")
    )

    message <- paste0(
      "some samples in have zero counts after filtering (you should filter out these samples)",
      "\n",
      samples_with_zero_counts
    )

    warn_micropraxis(message)
  }

  filtered_x <- x
  filtered_x$counts <- filtered_counts

  if (!is.null(taxonomy(x))) {
    # Taxonomy is filtered by row, not column
    filtered_taxonomy <- taxonomy(x)[where, , drop = FALSE]
    filtered_x$taxonomy <- filtered_taxonomy
  }

  if (is.null(colnames(filtered_counts))) {
    stop_internal("filtered_counts had no colnames")
  }

  filtered_x$feature_ids <- colnames(filtered_counts)

  # TODO: provenance

  filtered_x |> audit_mpd()
}
