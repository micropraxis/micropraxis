# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Filter samples
#'
#' @param x An object
#'
#' @param where A logical vector or predicate function used to filter samples
#'
#' @param drop_empty Whether to drop features that have zero counts in all
#' remaining samples. If `FALSE`, an error is raised when removing samples
#' leaves any such features.
#'
#' @export
#'
filter_samples <- function(x, where, drop_empty = TRUE) {
  UseMethod("filter_samples")
}

#' @rdname filter_samples
#' @export
#'
filter_samples.default <- function(x, where, drop_empty = TRUE) {
  stop_dispatch(
    generic = "filter_samples",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}


#' @rdname filter_samples
#' @export
#'
filter_samples.micropraxis_mpd <- function(x, where, drop_empty = TRUE) {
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

  # We need to see if removing samples caused any features to drop out.
  #
  # TODO: document that zero_count_features is using zero-ish, which should be fine because this should only be working on actual count data...but worth calling out?
  zero_count_features <- zero_count_features(filtered_counts)
  # TODO: validate the drop_empty argument up top before getting here
  if (length(zero_count_features) > 0 && isTRUE(drop_empty)) {
    # TODO: we still need to track the empty features so that we can track it
    # in provenance at some point.

    total_features <- ncol(filtered_counts)

    # We need to convert the list of indices to a boolean
    keep_these_features <- rep(TRUE, times = total_features)
    keep_these_features[zero_count_features] <- FALSE

    # Now, use the do_filter_features helper, because it will ensure internal
    # consistency in our return object. (TODO would be nice to have a
    # do_select_features so we wouldn't have to do the above conversion.)

    filtered_x |>
      # You might be wondering why drop_empty = FALSE here. Since this is sort
      # of like a k-core operation where k=1 on a bipartite graph, it is
      # impossible for this clean up step to need to recurse (that is, the
      # following do_filter_features step should not cause any more samples to
      # drop out to trigger a recursion). So setting drop_empty = FALSE works as
      # a sort of internal assertion. If the property doesn't hold, then
      # drop_empty=FALSE will cause the following do_filter_features to throw,
      # which will be sort of a confusing error to the user, but at least it
      # will signal a bug for us rather than silently mess up the data.
      do_filter_features(where = keep_these_features, drop_empty = FALSE)
  } else if (length(zero_count_features) > 0) {
    # If user passed in drop_empty = FALSE, then empty features become an
    # error that has to be reported.

    feature_ids <- colnames(filtered_counts)[zero_count_features]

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
  } else {
    # There are no zero count features
    filtered_x
  }
}
