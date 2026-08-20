#' Filter Features
#'
#' @param x An object
#'
#' @param where A logical vector or predicate function used to filter features.
#'   The result must retain at least two features.
#'
#' @param drop_empty Whether to drop empty features.
#'
#' @export
#'
filter_features <- function(x, where, drop_empty = FALSE) {
  UseMethod("filter_features")
}

#' @rdname filter_features
#' @export
#'
filter_features.default <- function(x, where, drop_empty = FALSE) {
  stop_dispatch(
    generic = "filter_features",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}


#' @rdname filter_features
#' @export
#'
filter_features.micropraxis_mpd <- function(x, where, drop_empty = FALSE) {
  validate_mpd(x)

  # TODO: assert data type, and other restrictions

  where_expression <- substitute(where)

  x |>
    do_filter_features(where, drop_empty) |>
    add_step(
      step = "filter_features",
      args = list(where = where, drop_empty = drop_empty),
      call = match.call()
    ) |>
    audit_mpd()
}

# Core feature-filtering machinery, shared by filter_features() and
# select_features(). Owns all the shape/edge-case checking (bad types, wrong
# length, all-TRUE/all-FALSE, zero-count stuff) and the actual subsetting.
#
# Does *not* call validate_mpd()/audit_mpd() or touch
# provenance. Those stay the responsibility of whichever public generic
# calls this, since only the caller knows the "real" user-facing argument
# (e.g. `keep` vs `where`) that should be recorded.
do_filter_features <- function(x, where, drop_empty) {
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
      "This operation would remove all features, which is not allowed."
    )
  }

  if (sum(where) == 1) {
    stop_assertion(
      paste(
        "This operation would leave only one feature,",
        "but at least two features are required."
      )
    )
  }

  if (all(where == TRUE)) {
    warn_micropraxis(
      "This operation would keep all features. Is that what you intended?"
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
      "Some samples in have zero counts after filtering.\n",
      "You should filter them out first, or pass `drop_empty = TRUE` to this method.\n",
      samples_with_zero_counts
    )

    stop_assertion(message)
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

  filtered_x
}
