# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `dataset_comparison` object constructor. Does no validation.
#
# It has no provenance: it is a report on two datasets, not an analysis step,
# and it would have two parents.
new_dataset_comparison <- function(
  overall,
  groups,
  removed_sample_ids,
  removed_feature_ids
) {
  new_micropraxis_object(
    list(
      overall = overall,
      groups = groups,
      removed_sample_ids = removed_sample_ids,
      removed_feature_ids = removed_feature_ids
    ),
    class = "micropraxis_dataset_comparison"
  )
}

# Called at the end of dataset_comparison() to verify the package produced a
# well-formed object. Throws internal_error on failure.
audit_dataset_comparison <- function(x) {
  audit_object_version(x)
}


#' Compare a dataset with a subset of it
#'
#' Reports how a dataset changed when samples and features were removed from
#' it, overall and within each group of samples. Use it to report the impact of
#' each filtering step, as reporting guidelines ask: how many samples,
#' features, and reads remain, and how much each group was affected.
#'
#' Keep the datasets you want to report on, and compare them. `before` and
#' `after` can be one step apart, or several, so you can report each step or
#' a whole chain at once.
#'
#' `after` must be a subset of `before`: the same data with some samples or
#' features removed, as by [filter_samples()], [filter_features()],
#' [select_samples()], and [select_features()], including samples or features
#' they drop because they were left empty. This is checked through the data, not
#' the provenance: `after` must hold no sample or feature that `before` doesn't,
#' and its counts must equal those of `before` for the samples and features it
#' keeps. (This is checked for you.) Datasets whose features were grouped with
#' [group_features_by_taxonomy()], or whose counts were changed, for example by
#' zero replacement, can't be compared this way. To report on a grouping, use
#' [taxonomy_grouping_summary()]. A dataset compared with itself reports no
#' change.
#'
#' With `group_by`, the change is also reported within each group of samples.
#' Groups always come from `before`. A group whose samples were all removed
#' still appears, with no samples after.
#'
#' A feature observed in a group before can be lost to it in two ways: it was
#' removed from the dataset, or it remains but none of the group's remaining
#' samples have it, for example because the samples that had it were removed.
#' These are counted separately.
#'
#' The comparison has no provenance, since it describes two datasets rather
#' than an analysis step. Each dataset's own provenance records how it was
#' made.
#'
#' @param before A dataset of counts.
#' @param after A dataset of counts that is a subset of `before`.
#' @param group_by `NULL`, the default, to compare only the datasets as a
#'   whole, or the name of a sample data column of `before`. Each distinct value
#'   is a group. Groups are in factor level order for a factor, with unused
#'   levels left out, and otherwise in sorted order. The column must not contain
#'   `NA`, and must have the same values in `after` for the samples it keeps.
#'
#' @return A `micropraxis_dataset_comparison` object (see
#'   [micropraxis_classes]), a list with these fields:
#'   \describe{
#'     \item{`overall`}{A data frame with one row and the columns
#'       `sample_count_before`, `sample_count_after`, `feature_count_before`,
#'       `feature_count_after`, `read_count_before`, and `read_count_after`.}
#'     \item{`groups`}{`NULL` when `group_by` is `NULL`. Otherwise, a data
#'       frame with one row per group of `before`, with the group labels as row
#'       names and these columns:
#'       \describe{
#'         \item{`sample_count_before`, `sample_count_after`}{Number of samples
#'           in the group.}
#'         \item{`read_count_before`, `read_count_after`}{Total reads across
#'           the samples of the group.}
#'         \item{`observed_feature_count_before`,
#'           `observed_feature_count_after`}{Number of features with a
#'           non-zero count in at least one sample of the group.}
#'         \item{`removed_feature_count`}{Number of features observed in the
#'           group before that were removed from the dataset.}
#'         \item{`no_longer_observed_feature_count`}{Number of features
#'           observed in the group before that remain in the dataset but are
#'           no longer observed in the group.}
#'         \item{`lost_feature_fraction`}{The fraction of the features observed
#'           in the group before that are no longer observed in it, for either
#'           reason.}
#'       }}
#'     \item{`removed_sample_ids`}{A character vector of the IDs of the samples
#'       of `before` that are not in `after`, in the order of `before`.}
#'     \item{`removed_feature_ids`}{A character vector of the IDs of the
#'       features of `before` that are not in `after`, in the order of
#'       `before`.}
#'   }
#'
#' @seealso [group_overview()] for the group sizes of a single dataset.
#'
#' @examples
#' raw <- do.call(micropraxis, moving_pictures)
#'
#' # Keep features observed in at least 10% of samples.
#' prevalence <- colMeans(raw$counts > 0)
#' filtered <- filter_features(raw, where = prevalence >= 0.1)
#'
#' comparison <- dataset_comparison(raw, filtered, group_by = "body_site")
#' comparison
#'
#' # Features present in fewer than 10% of samples were removed, reducing the
#' # table from this many features ...
#' comparison$overall$feature_count_before
#' # ... to this many,
#' comparison$overall$feature_count_after
#' # and each body site lost this fraction of the features observed in it.
#' comparison$groups[, "lost_feature_fraction", drop = FALSE]
#'
#' @export
#'
dataset_comparison <- function(before, after, group_by = NULL) {
  UseMethod("dataset_comparison")
}

#' @rdname dataset_comparison
#' @export
#'
dataset_comparison.default <- function(before, after, group_by = NULL) {
  stop_dispatch(
    generic = "dataset_comparison",
    actual_class = class(before),
    call = sys.call(-1L)
  )
}

#' @rdname dataset_comparison
#' @export
#'
dataset_comparison.micropraxis_dataset <- function(
  before,
  after,
  group_by = NULL
) {
  user_call <- sys.call(-1L)

  if (!inherits(after, "micropraxis_dataset")) {
    stop_argument("`after` must be a micropraxis dataset", call = user_call)
  }

  validate_dataset(before, call = user_call)
  validate_dataset(after, call = user_call)
  assert_counts_for_comparison(before, argument = "before", call = user_call)
  assert_counts_for_comparison(after, argument = "after", call = user_call)

  groups <- NULL
  if (!is.null(group_by)) {
    groups <- sample_groups(before$sample_data, group_by, call = user_call)
    names(groups) <- rownames(before$counts)
  }

  assert_subset_of(before, after, call = user_call)
  if (!is.null(group_by)) {
    assert_same_groups(before, after, group_by, call = user_call)
  }

  comparison <- do_compare_counts(before$counts, after$counts, groups)

  audit_dataset_comparison(comparison)

  comparison
}

# Used instead of assert_data_type() so the error can say why only counts are
# compared, without naming the functions that change values, which may change.
assert_counts_for_comparison <- function(x, argument, call) {
  current <- data_type(x)

  if (!identical(current, "counts")) {
    stop_state(
      message = paste0(
        "cannot compare: `",
        argument,
        "` does not hold counts. The comparison is computed from counts, ",
        "and samples and features are removed while the data are still ",
        "counts, so compare the datasets from before their values were ",
        "transformed."
      ),
      current = current,
      expected = "counts",
      call = call
    )
  }

  invisible(x)
}

# Checks that `after` is `before` with samples or features removed and nothing
# else changed. Lineage is checked through the data rather than the provenance,
# which accepts exactly the cases where the comparison is well-defined, however
# `after` was made. Comparing provenance would also have to compare predicate
# closures, which identical() can tell apart for objects saved and reloaded
# separately even when they are the same.
assert_subset_of <- function(before, after, call) {
  before_sample_ids <- rownames(before$counts)
  before_feature_ids <- colnames(before$counts)
  after_sample_ids <- rownames(after$counts)
  after_feature_ids <- colnames(after$counts)

  extra_sample_ids <- setdiff(after_sample_ids, before_sample_ids)
  extra_feature_ids <- setdiff(after_feature_ids, before_feature_ids)

  if (length(extra_sample_ids) > 0 || length(extra_feature_ids) > 0) {
    before_state <- attr(before, "micropraxis_state", exact = TRUE)
    after_state <- attr(after, "micropraxis_state", exact = TRUE)
    after_is_grouped <- is.null(
      before_state$features_grouped_by_taxonomy_level
    ) &&
      !is.null(after_state$features_grouped_by_taxonomy_level)

    if (after_is_grouped) {
      stop_argument(
        paste0(
          "the features of `after` were grouped with ",
          "group_features_by_taxonomy(), which changes the feature IDs, so ",
          "`after` is not a subset of `before`. To report on the grouping, ",
          "use taxonomy_grouping_summary() on the dataset before grouping."
        ),
        call = call
      )
    }

    before_is_subset <- all(before_sample_ids %in% after_sample_ids) &&
      all(before_feature_ids %in% after_feature_ids)

    if (before_is_subset) {
      stop_argument(
        paste0(
          "`before` is a subset of `after`, not the other way round. ",
          "Did you swap them?"
        ),
        call = call
      )
    }

    stop_argument(
      paste0(
        "`after` is not a subset of `before`. ",
        describe_extra_ids("samples", extra_sample_ids),
        describe_extra_ids("features", extra_feature_ids),
        "`after` must be `before` with samples or features removed, as by ",
        "filter_*() and select_*()."
      ),
      call = call
    )
  }

  kept_counts <- before$counts[
    after_sample_ids,
    after_feature_ids,
    drop = FALSE
  ]
  if (!identical(kept_counts, after$counts)) {
    stop_argument(
      paste0(
        "the counts of `after` differ from those of `before` for the samples ",
        "and features they share. `after` must be `before` with samples or ",
        "features removed, as by filter_*() and select_*(), and no counts ",
        "changed (for example by zero replacement)."
      ),
      call = call
    )
  }

  invisible(after)
}

# Builds one sentence of the "not a subset" error, or nothing when there are no
# extra IDs. Long ID lists are truncated since tables can have thousands of
# features.
describe_extra_ids <- function(kind, ids, shown = 10) {
  if (length(ids) == 0) {
    return("")
  }

  listed <- paste(utils::head(ids, shown), collapse = ", ")
  if (length(ids) > shown) {
    listed <- paste0(listed, ", and ", length(ids) - shown, " more")
  }

  paste0("It has ", kind, " that `before` doesn't: ", listed, ". ")
}

# Groups come from `before`, so the comparison is only meaningful if each
# retained sample is in the same group in `after`.
assert_same_groups <- function(before, after, group_by, call) {
  after_sample_ids <- rownames(after$counts)
  before_values <- before$sample_data[after_sample_ids, group_by, drop = TRUE]
  after_values <- after$sample_data[[group_by]]

  if (!identical(before_values, after_values)) {
    stop_argument(
      paste0(
        "the `group_by` column '",
        group_by,
        "' of `after` differs from that of `before` for the samples they share"
      ),
      call = call
    )
  }

  invisible(after)
}

# Does all the computation from plain inputs, so that a future version that
# rebuilds intermediate datasets itself can reuse it, and the definitions of
# the reported quantities can't diverge between the two.
#
# `before_counts` and `after_counts` are sample-by-feature count matrices, with
# `after_counts` a subset of `before_counts`. `groups` is `NULL` for no
# grouping, or a factor with one entry per sample of `before_counts`, named by
# sample ID (see sample_groups()).
do_compare_counts <- function(before_counts, after_counts, groups) {
  removed_sample_ids <- setdiff(rownames(before_counts), rownames(after_counts))
  removed_feature_ids <- setdiff(
    colnames(before_counts),
    colnames(after_counts)
  )

  overall <- data.frame(
    sample_count_before = nrow(before_counts),
    sample_count_after = nrow(after_counts),
    feature_count_before = ncol(before_counts),
    feature_count_after = ncol(after_counts),
    read_count_before = sum(before_counts),
    read_count_after = sum(after_counts)
  )

  groups_table <- if (is.null(groups)) {
    NULL
  } else {
    compare_groups(before_counts, after_counts, removed_feature_ids, groups)
  }

  new_dataset_comparison(
    overall = overall,
    groups = groups_table,
    removed_sample_ids = removed_sample_ids,
    removed_feature_ids = removed_feature_ids
  )
}

# Builds the `groups` table of a comparison. The arguments are as for
# do_compare_counts(), with `groups` not NULL.
compare_groups <- function(
  before_counts,
  after_counts,
  removed_feature_ids,
  groups
) {
  # Subsetting keeps every level, so a group with no samples left in `after`
  # still gets a row.
  after_groups <- groups[rownames(after_counts)]

  overview_before <- do_group_overview(before_counts, groups)
  overview_after <- do_group_overview(after_counts, after_groups)

  observed_before <- observed_feature_ids_by_group(before_counts, groups)

  # A feature observed in a group after was observed in it before, since the
  # counts of `after` are a subset of those of `before`. So every feature
  # observed before and not after was either removed or is no longer observed.
  removed_feature_counts <- vapply(
    observed_before,
    function(ids) sum(ids %in% removed_feature_ids),
    integer(1)
  )
  lost_feature_counts <- overview_before$observed_feature_count -
    overview_after$observed_feature_count

  data.frame(
    sample_count_before = overview_before$sample_count,
    sample_count_after = overview_after$sample_count,
    read_count_before = overview_before$read_count,
    read_count_after = overview_after$read_count,
    observed_feature_count_before = overview_before$observed_feature_count,
    observed_feature_count_after = overview_after$observed_feature_count,
    removed_feature_count = unname(removed_feature_counts),
    no_longer_observed_feature_count = unname(
      lost_feature_counts - removed_feature_counts
    ),
    lost_feature_fraction = lost_feature_counts /
      overview_before$observed_feature_count,
    row.names = levels(groups)
  )
}

# Returns a list, named and ordered by the levels of `groups`, of the IDs of
# the features observed in each group.
observed_feature_ids_by_group <- function(counts, groups) {
  lapply(
    split_counts_by_group(counts, groups),
    function(counts_in_group) {
      colnames(counts_in_group)[colSums(counts_in_group > 0) > 0]
    }
  )
}


#' Print method for `micropraxis_dataset_comparison` objects.
#'
#' @rdname print
#' @export
#'
print.micropraxis_dataset_comparison <- function(x, ...) {
  check_object_version(x, call = quote(print(x)))

  overall <- x$overall
  overall_labels <- format(c("samples", "features", "reads"), justify = "right")
  overall_changes <- c(
    format_change(overall$sample_count_before, overall$sample_count_after),
    format_change(overall$feature_count_before, overall$feature_count_after),
    format_change(overall$read_count_before, overall$read_count_after)
  )

  cat(
    "A micropraxis dataset comparison:\n",
    paste0("  ", overall_labels, ": ", overall_changes, "\n"),
    sep = ""
  )

  if (is.null(x$groups)) {
    return(invisible(x))
  }

  cat("\nBy group:\n")
  groups <- x$groups
  lost_feature_counts <- groups$removed_feature_count +
    groups$no_longer_observed_feature_count
  groups_display <- data.frame(
    samples = format_change(
      groups$sample_count_before,
      groups$sample_count_after
    ),
    reads = format_change(groups$read_count_before, groups$read_count_after),
    `observed features` = format_change(
      groups$observed_feature_count_before,
      groups$observed_feature_count_after
    ),
    `lost features` = paste0(
      format(lost_feature_counts),
      " (",
      format(round(100 * groups$lost_feature_fraction, 1), nsmall = 1),
      "%)"
    ),
    row.names = rownames(groups),
    check.names = FALSE
  )
  print(groups_display, right = FALSE)

  invisible(x)
}

format_change <- function(before, after) {
  paste(format(before), "->", format(after))
}


#' Convert a dataset comparison to a data frame
#'
#' Flattens the per-group table of a dataset comparison, moving the group
#' labels into a column, for joining and plotting.
#'
#' @param x A `micropraxis_dataset_comparison` object, as returned by
#'   [dataset_comparison()].
#'
#' @param row.names Provide row names for the output data frame.
#'
#' @param ... Any additional arguments to this function are ignored.
#'
#' @return A data frame with one row per group: a `group` column with the
#'   group label, followed by the columns of the `groups` field of `x`. When
#'   `x` was made without `group_by`, it has the same columns and no rows.
#'
#' @export
as.data.frame.micropraxis_dataset_comparison <- function(
  x,
  row.names = NULL,
  ...
) {
  check_object_version(x, call = sys.call(-1L))

  # Without grouping there are no per-group rows, but the columns are the same,
  # so code that binds or filters the result needn't check which case it got.
  if (is.null(x$groups)) {
    result <- data.frame(
      group = character(0),
      sample_count_before = integer(0),
      sample_count_after = integer(0),
      read_count_before = numeric(0),
      read_count_after = numeric(0),
      observed_feature_count_before = integer(0),
      observed_feature_count_after = integer(0),
      removed_feature_count = integer(0),
      no_longer_observed_feature_count = integer(0),
      lost_feature_fraction = numeric(0)
    )
    rownames(result) <- row.names
    return(result)
  }

  result <- data.frame(
    group = rownames(x$groups),
    x$groups,
    row.names = NULL
  )
  rownames(result) <- row.names

  result
}
