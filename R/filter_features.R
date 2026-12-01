# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Filter Features
#'
#' Features can only be filtered while the data are counts, so filter before
#' [clr()]. Each CLR value depends on every feature in its sample, so after
#' dropping features the remaining values would no longer be the CLR of the
#' features that remain.
#'
#' @param x A dataset with `data_type` `"counts"`.
#'
#' @param where A logical vector or predicate function used to filter features.
#'   The result must retain at least two features. `NA` is not allowed.
#'
#' @param drop_empty_samples Whether to drop samples that have zero counts in
#' all remaining features. If `FALSE`, an error is raised when removing features
#' leaves any such samples. The default is `TRUE`, unlike the `drop_empty_*`
#' arguments of [micropraxis()]: here the samples are left empty by the filter
#' you asked for, so dropping them follows from it.
#'
#' @return The filtered dataset, with its sample data and taxonomy subset to
#'   match and a `"filter_features"` step added to its provenance.
#'
#' @export
#'
filter_features <- function(x, where, drop_empty_samples = TRUE) {
  UseMethod("filter_features")
}

#' @rdname filter_features
#' @export
#'
filter_features.default <- function(x, where, drop_empty_samples = TRUE) {
  stop_dispatch(
    generic = "filter_features",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}


#' @rdname filter_features
#' @export
#'
filter_features.micropraxis_dataset <- function(
  x,
  where,
  drop_empty_samples = TRUE
) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)
  check_flag(drop_empty_samples, "drop_empty_samples", call = user_call)
  assert_data_type(x, allowed = "counts", call = user_call)

  where_expression <- substitute(where)

  x |>
    do_filter_features(where, drop_empty_samples, call = user_call) |>
    add_step(
      step = "filter_features",
      arguments = list(where = where, drop_empty_samples = drop_empty_samples),
      call = match.call()
    ) |>
    audit_dataset()
}

# Core feature-filtering machinery, shared by filter_features() and
# select_features(). Owns all the shape/edge-case checking (bad types, wrong
# length, all-TRUE/all-FALSE, zero-count stuff) and the actual subsetting.
#
# Does *not* call validate_dataset()/audit_dataset() or touch
# provenance. Those stay the responsibility of whichever public generic
# calls this, since only the caller knows the "real" user-facing argument
# (e.g. `keep` vs `where`) that should be recorded. `call` is the user's
# call to that generic, which the errors name.
do_filter_features <- function(x, where, drop_empty_samples, call) {
  nfeatures <- ncol(x$counts)

  if (is.function(where)) {
    where <- apply(x$counts, 2, where)
  }

  if (!is.vector(where)) {
    stop_argument("'where' must evaluate to a logical vector", call = call)
  }

  if (!is.logical(where)) {
    stop_argument("'where' must evaluate to a logical vector", call = call)
  }

  # NA is rejected rather than taken as FALSE: whether to keep a feature with an
  # unknown value is the caller's decision, and silently dropping it would hide
  # that one was made. `%in%` or `!is.na()` make the choice explicit.
  if (anyNA(where)) {
    stop_argument(
      paste(
        "'where' must not contain NA;",
        "use %in% or !is.na() to decide which features to keep"
      ),
      call = call
    )
  }

  if (length(where) != nfeatures) {
    stop_argument(
      "'where' must be the same length as the number of features",
      call = call
    )
  }

  if (all(where == FALSE)) {
    stop_argument(
      "This operation would remove all features, which is not allowed.",
      call = call
    )
  }

  if (sum(where) == 1) {
    stop_argument(
      paste(
        "This operation would leave only one feature,",
        "but at least two features are required."
      ),
      call = call
    )
  }

  if (all(where == TRUE)) {
    warn_micropraxis(
      "This operation would keep all features. Is that what you intended?",
      call = call
    )
  }

  # This handles the taxonomy as well
  filtered_x <- subset_dataset(
    x,
    # We don't drop samples here
    keep_samples = rep(TRUE, times = nrow(x$counts)),
    keep_features = where
  )
  filtered_counts <- filtered_x$counts

  # We need to see if removing features caused any samples to drop out.
  #
  # zero_count_samples() uses all_zeroish(), which would also count values
  # such as "0" or FALSE as zero. Counts are validated as finite doubles, so
  # here it is an exact zero check.
  zero_count_samples <- zero_count_samples(filtered_counts)

  if (length(zero_count_samples) > 0 && drop_empty_samples) {
    # TODO: we still need to track the empty samples so that we can track it
    # in provenance at some point.

    total_samples <- nrow(filtered_counts)

    # We need to convert the list of indices to a boolean
    keep_these_samples <- rep(TRUE, times = total_samples)
    keep_these_samples[zero_count_samples] <- FALSE

    # Now, use the do_filter_samples helper, because it will ensure internal
    # consistency in our return object. (TODO would be nice to have a
    # do_select_samples so we wouldn't have to do the above conversion.)

    filtered_x |>
      # You might be wondering why drop_empty_features = FALSE here. Since this
      # is sort of like a k-core operation where k=1 on a bipartite graph, it is
      # impossible for this clean up step to need to recurse (that is, the
      # following do_filter_samples step should not cause any more features to
      # drop out to trigger a recursion). So setting drop_empty_features = FALSE
      # works as a sort of internal assertion. If the property doesn't hold,
      # then drop_empty_features = FALSE will cause the following
      # do_filter_samples to throw, which will be sort of a confusing error to
      # the user, but at least it will signal a bug for us rather than silently
      # mess up the data.
      do_filter_samples(
        where = keep_these_samples,
        drop_empty_features = FALSE,
        call = call
      )
  } else if (length(zero_count_samples) > 0) {
    # If user passed in drop_empty_samples = FALSE, then empty samples become an
    # error that has to be reported.

    sample_ids <- rownames(filtered_counts)[zero_count_samples]

    samples_with_zero_counts <- paste0(
      "sample_ids: ",
      paste(sample_ids, collapse = ", ")
    )

    message <- paste0(
      "Some samples have zero counts after filtering\n",
      "You should filter them out first, or pass `drop_empty_samples = TRUE` to this method.\n",
      samples_with_zero_counts
    )

    stop_argument(message, call = call)
  } else {
    # There are no zero count samples
    filtered_x
  }
}
