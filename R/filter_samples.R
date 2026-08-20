#' Filter samples
#'
#' @param x An object
#'
#' @param where A logical vector or predicate function used to filter samples
#'
#' @param drop_empty Whether to drop empty features.
#'
#' @export
#'
filter_samples <- function(x, where, drop_empty = FALSE) {
  UseMethod("filter_samples")
}

#' @rdname filter_samples
#' @export
#'
filter_samples.default <- function(x, where, drop_empty = FALSE) {
  stop_dispatch(
    generic = "filter_samples",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}


#' @rdname filter_samples
#' @export
#'
filter_samples.micropraxis_mpd <- function(x, where, drop_empty = FALSE) {
  validate_mpd(x)

  # TODO: assert data type, and other restrictions

  where_expression <- substitute(where)

  x |>
    do_filter_samples(where, drop_empty) |>
    add_step(
      step = "filter_samples",
      args = list(where = where, drop_empty = drop_empty),
      call = match.call()
    ) |>
    audit_mpd()
}

# Core sample-filtering machinery, shared by filter_samples() and
# select_samples(). Owns all the shape/edge-case checking (bad types, wrong
# length, all-TRUE/all-FALSE, zero-count stuff) and the actual subsetting.
#
# Does *not* call validate_mpd()/audit_mpd() or touch
# provenance. Those stay the responsibility of whichever public generic
# calls this, since only the caller knows the "real" user-facing argument
# (e.g. `keep` vs `where`) that should be recorded.
do_filter_samples <- function(x, where, drop_empty) {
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
      "This operation would remove all samples, which is not allowed."
    )
  }

  if (all(where == TRUE)) {
    warn_micropraxis(
      "This operation would keep all samples. Is that what you intended?"
    )
  }

  filtered_counts <- counts(x)[where, , drop = FALSE]

  # Note: the sum method is okay here since this is only allowed to run on zero
  # or positive count values.
  if (any(colSums(filtered_counts) == 0)) {
    feature_ids <- colnames(filtered_counts)[colSums(filtered_counts) == 0]

    features_with_zero_counts <- paste0(
      "feature_ids: ",
      paste(feature_ids, collapse = ", ")
    )

    message <- paste0(
      "Some features in have zero counts after filtering\n",
      "You should filter them out first, or pass `drop_empty = TRUE` to this method.\n",
      features_with_zero_counts
    )

    stop_assertion(message)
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

  filtered_x
}
