# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Filter samples
#'
#' Samples can only be filtered while the data are counts, so filter before
#' [clr()]. `drop_empty_features` treats a feature that is zero in every
#' remaining sample as absent, but in CLR data such a feature sits at the
#' geometric mean of every sample and is not absent at all.
#'
#' @param x A dataset with `data_type` `"counts"`.
#'
#' @param where A logical vector or predicate function used to filter samples.
#'   `NA` is not allowed; use `%in%` or `!is.na()` to decide what happens to
#'   samples with missing values.
#'
#' @param drop_empty_features Whether to drop features that have zero counts in
#' all remaining samples. If `FALSE`, an error is raised when removing samples
#' leaves any such features. The default is `TRUE`, unlike the `drop_empty_*`
#' arguments of [micropraxis()]: here the features are left empty by the filter
#' you asked for, so dropping them follows from it.
#'
#' @return The filtered dataset, with its sample data and taxonomy subset to
#'   match and a `"filter_samples"` step added to its provenance.
#'
#' @export
#'
filter_samples <- function(x, where, drop_empty_features = TRUE) {
  UseMethod("filter_samples")
}

#' @rdname filter_samples
#' @export
#'
filter_samples.default <- function(x, where, drop_empty_features = TRUE) {
  stop_dispatch(
    generic = "filter_samples",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}


#' @rdname filter_samples
#' @export
#'
filter_samples.micropraxis_dataset <- function(
  x,
  where,
  drop_empty_features = TRUE
) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)
  check_flag(drop_empty_features, "drop_empty_features", call = user_call)
  assert_data_type(x, allowed = "counts", call = user_call)

  where_expression <- substitute(where)

  x |>
    do_filter_samples(where, drop_empty_features, call = user_call) |>
    add_step(
      step = "filter_samples",
      arguments = list(
        where = where,
        drop_empty_features = drop_empty_features
      ),
      call = match.call()
    ) |>
    audit_dataset()
}

# Core sample-filtering machinery, shared by filter_samples() and
# select_samples(). Owns all the shape/edge-case checking (bad types, wrong
# length, all-TRUE/all-FALSE, zero-count stuff) and the actual subsetting.
#
# Does *not* call validate_dataset()/audit_dataset() or touch
# provenance. Those stay the responsibility of whichever public generic
# calls this, since only the caller knows the "real" user-facing argument
# (e.g. `keep` vs `where`) that should be recorded. `call` is the user's
# call to that generic, which the errors name.
do_filter_samples <- function(x, where, drop_empty_features, call) {
  nsamples <- nrow(x$counts)

  if (is.function(where)) {
    where <- apply(x$counts, 1, where)
  }

  if (!is.vector(where)) {
    stop_argument("'where' must evaluate to a logical vector", call = call)
  }

  if (!is.logical(where)) {
    stop_argument("'where' must evaluate to a logical vector", call = call)
  }

  # NA is rejected rather than taken as FALSE: whether to keep a sample with an
  # unknown value is the caller's decision, and silently dropping it would hide
  # that one was made. `%in%` or `!is.na()` make the choice explicit.
  if (anyNA(where)) {
    stop_argument(
      paste(
        "'where' must not contain NA;",
        "use %in% or !is.na() to decide which samples to keep"
      ),
      call = call
    )
  }

  if (length(where) != nsamples) {
    stop_argument(
      "'where' must be the same length as the number of samples",
      call = call
    )
  }

  if (all(where == FALSE)) {
    stop_argument(
      "This operation would remove all samples, which is not allowed.",
      call = call
    )
  }

  if (all(where == TRUE)) {
    warn_micropraxis(
      "This operation would keep all samples. Is that what you intended?",
      call = call
    )
  }

  # This handles the sample_data as well
  filtered_x <- subset_dataset(
    x,
    keep_samples = where,
    # We don't drop features here
    keep_features = rep(TRUE, times = ncol(x$counts))
  )
  filtered_counts <- filtered_x$counts

  # We need to see if removing samples caused any features to drop out.
  #
  # zero_count_features() uses all_zeroish(), which would also count values
  # such as "0" or FALSE as zero. Counts are validated as finite doubles, so
  # here it is an exact zero check.
  zero_count_features <- zero_count_features(filtered_counts)
  if (length(zero_count_features) > 0 && drop_empty_features) {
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
      # You might be wondering why drop_empty_samples = FALSE here. Since this
      # is sort of like a k-core operation where k=1 on a bipartite graph, it is
      # impossible for this clean up step to need to recurse (that is, the
      # following do_filter_features step should not cause any more samples to
      # drop out to trigger a recursion). So setting drop_empty_samples = FALSE
      # works as a sort of internal assertion. If the property doesn't hold,
      # then drop_empty_samples = FALSE will cause the following
      # do_filter_features to throw, which will be sort of a confusing error to
      # the user, but at least it will signal a bug for us rather than silently
      # mess up the data.
      do_filter_features(
        where = keep_these_features,
        drop_empty_samples = FALSE,
        call = call
      )
  } else if (length(zero_count_features) > 0) {
    # If user passed in drop_empty_features = FALSE, then empty features become
    # an error that has to be reported.

    feature_ids <- colnames(filtered_counts)[zero_count_features]

    features_with_zero_counts <- paste0(
      "feature_ids: ",
      paste(feature_ids, collapse = ", ")
    )

    message <- paste0(
      "Some features have zero counts after filtering\n",
      "You should filter them out first, or pass `drop_empty_features = TRUE` to this method.\n",
      features_with_zero_counts
    )

    stop_argument(message, call = call)
  } else {
    # There are no zero count features
    filtered_x
  }
}
