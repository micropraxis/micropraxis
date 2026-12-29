# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `taxonomy_grouping_summary` object constructor. Does no validation.
#
# Like a dataset comparison, it has no provenance: it is a report on a dataset,
# not an analysis step.
new_taxonomy_grouping_summary <- function(level, overall, groups) {
  new_micropraxis_object(
    list(level = level, overall = overall, groups = groups),
    class = "micropraxis_taxonomy_grouping_summary"
  )
}

# Called at the end of taxonomy_grouping_summary() to verify the package
# produced a well-formed object. Throws internal_error on failure.
audit_taxonomy_grouping_summary <- function(x) {
  audit_object_version(x)
}


#' Summarize what grouping features by taxonomy does
#'
#' Reports what [group_features_by_taxonomy()] does to a dataset at a taxonomy
#' level: how many features it starts with and how many remain, and how many
#' features and reads are unassigned at that level. Use it to report an
#' amalgamation step, as reporting guidelines ask, including how unclassified
#' features were handled and how many were affected.
#'
#' Run it on the dataset you group, before or after grouping it. The summary is
#' computed from the same mapping of features to groups that
#' [group_features_by_taxonomy()] uses, so the two always agree.
#'
#' Grouping joins each feature's taxonomy path down to `level`, so every
#' distinct path becomes one feature. A feature is unassigned at `level` when
#' its entry there is `NA`, whatever its higher levels hold:
#' `"Bacteria;NA;NA"` and `"Bacteria;Bacillota;NA"` are both unassigned at the
#' third level. Unassigned features are not dropped. Those with the same path
#' are grouped together, so unassigned features under different parents give
#' different features after grouping, and `unassigned_feature_count_after`
#' counts them.
#'
#' The level, and the method, are recorded in the provenance of the grouped
#' dataset. Like [dataset_comparison()], the summary itself has no provenance.
#'
#' @param x A dataset of counts with a taxonomy, whose features have not been
#'   grouped yet.
#' @param level The taxonomy level to group by, as for
#'   [group_features_by_taxonomy()].
#' @param group_by `NULL`, the default, to summarize only the dataset as a
#'   whole, or the name of a sample data column. Each distinct value is a
#'   group. Groups are in factor level order for a factor, with unused levels
#'   left out, and otherwise in sorted order. The column must not contain
#'   `NA`; remove those samples first with [filter_samples()].
#'
#' @return A `micropraxis_taxonomy_grouping_summary` object (see
#'   [micropraxis_classes]), a list with these fields:
#'   \describe{
#'     \item{`level`}{The taxonomy level, a single string.}
#'     \item{`overall`}{A data frame with one row and these columns:
#'       \describe{
#'         \item{`feature_count_before`, `feature_count_after`}{Number of
#'           features before and after grouping.}
#'         \item{`unassigned_feature_count_before`,
#'           `unassigned_feature_count_after`}{Number of features unassigned
#'           at `level` before and after grouping.}
#'         \item{`read_count`}{Total reads, which grouping doesn't change.}
#'         \item{`unassigned_read_count`}{Reads in features unassigned at
#'           `level`.}
#'         \item{`unassigned_read_fraction`}{The fraction of reads in features
#'           unassigned at `level`.}
#'       }}
#'     \item{`groups`}{`NULL` when `group_by` is `NULL`. Otherwise, a data
#'       frame with one row per group of samples, with the group labels as row
#'       names and these columns:
#'       \describe{
#'         \item{`sample_count`}{Number of samples in the group.}
#'         \item{`read_count`}{Total reads across the samples of the group.}
#'         \item{`observed_feature_count_before`,
#'           `observed_feature_count_after`}{Number of features with a
#'           non-zero count in at least one sample of the group, before and
#'           after grouping.}
#'         \item{`unassigned_read_count`}{Reads of the group in features
#'           unassigned at `level`.}
#'         \item{`unassigned_read_fraction`}{The fraction of the group's reads
#'           in features unassigned at `level`.}
#'       }}
#'   }
#'
#' @seealso [dataset_comparison()] for reporting filtering steps.
#'
#' @examples
#' x <- do.call(micropraxis, moving_pictures)
#'
#' grouping_summary <- taxonomy_grouping_summary(
#'   x,
#'   level = "genus",
#'   group_by = "body_site"
#' )
#' grouping_summary
#'
#' # The grouping it describes:
#' grouped <- group_features_by_taxonomy(x, level = "genus")
#'
#' @export
#'
taxonomy_grouping_summary <- function(x, level, group_by = NULL) {
  UseMethod("taxonomy_grouping_summary")
}

#' @rdname taxonomy_grouping_summary
#' @export
#'
taxonomy_grouping_summary.default <- function(x, level, group_by = NULL) {
  stop_dispatch(
    generic = "taxonomy_grouping_summary",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname taxonomy_grouping_summary
#' @export
#'
taxonomy_grouping_summary.micropraxis_dataset <- function(
  x,
  level,
  group_by = NULL
) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)
  assert_data_type(x, allowed = "counts", call = user_call)
  refute_features_grouped_by_taxonomy(
    attr(x, "micropraxis_state", exact = TRUE),
    call = user_call
  )

  group_ids <- taxonomy_group_ids(x$taxonomy, level, call = user_call)
  unassigned <- is.na(x$taxonomy[, level])

  groups <- NULL
  if (!is.null(group_by)) {
    groups <- sample_groups(x$sample_data, group_by, call = user_call)
  }

  grouping_summary <- new_taxonomy_grouping_summary(
    level = level,
    overall = summarize_taxonomy_grouping(x$counts, group_ids, unassigned),
    groups = if (is.null(groups)) {
      NULL
    } else {
      summarize_taxonomy_grouping_by_group(
        x$counts,
        group_ids,
        unassigned,
        groups
      )
    }
  )

  audit_taxonomy_grouping_summary(grouping_summary)

  grouping_summary
}

# `group_ids` gives each feature's group (see taxonomy_group_ids()), and
# `unassigned` is a logical vector marking the features that are NA at the
# level. Both have one entry per column of `counts`.
summarize_taxonomy_grouping <- function(counts, group_ids, unassigned) {
  read_count <- sum(counts)
  unassigned_read_count <- sum(counts[, unassigned, drop = FALSE])

  data.frame(
    feature_count_before = ncol(counts),
    feature_count_after = length(unique(group_ids)),
    unassigned_feature_count_before = sum(unassigned),
    unassigned_feature_count_after = length(unique(group_ids[unassigned])),
    read_count = read_count,
    unassigned_read_count = unassigned_read_count,
    unassigned_read_fraction = unassigned_read_count / read_count
  )
}

# As summarize_taxonomy_grouping(), with `groups` a factor of sample groups
# (see sample_groups()).
summarize_taxonomy_grouping_by_group <- function(
  counts,
  group_ids,
  unassigned,
  groups
) {
  group_counts <- split_counts_by_group(counts, groups)

  observed_feature_counts_before <- vapply(
    group_counts,
    function(counts_in_group) sum(colSums(counts_in_group > 0) > 0),
    integer(1)
  )

  # Counts are non-negative, so a grouped feature is observed in a group
  # exactly when one of the features grouped into it is.
  observed_feature_counts_after <- vapply(
    group_counts,
    function(counts_in_group) {
      observed <- colSums(counts_in_group > 0) > 0
      length(unique(group_ids[observed]))
    },
    integer(1)
  )
  read_counts <- vapply(group_counts, sum, numeric(1))
  unassigned_read_counts <- vapply(
    group_counts,
    function(counts_in_group) sum(counts_in_group[, unassigned, drop = FALSE]),
    numeric(1)
  )

  data.frame(
    sample_count = unname(vapply(group_counts, nrow, integer(1))),
    read_count = unname(read_counts),
    observed_feature_count_before = unname(observed_feature_counts_before),
    observed_feature_count_after = unname(observed_feature_counts_after),
    unassigned_read_count = unname(unassigned_read_counts),
    unassigned_read_fraction = unname(unassigned_read_counts / read_counts),
    row.names = levels(groups)
  )
}


#' Print method for `micropraxis_taxonomy_grouping_summary` objects.
#'
#' @rdname print
#' @export
#'
print.micropraxis_taxonomy_grouping_summary <- function(x, ...) {
  check_object_version(x, call = quote(print(x)))

  overall <- x$overall
  overall_labels <- format(
    c("features", "unassigned features", "unassigned reads"),
    justify = "right"
  )
  overall_values <- c(
    format_change(overall$feature_count_before, overall$feature_count_after),
    format_change(
      overall$unassigned_feature_count_before,
      overall$unassigned_feature_count_after
    ),
    format_share(
      overall$unassigned_read_count,
      overall$read_count,
      overall$unassigned_read_fraction
    )
  )

  cat(
    sprintf(
      "A micropraxis taxonomy grouping summary at level %s:\n",
      encodeString(x$level, quote = "\"")
    ),
    paste0("  ", overall_labels, ": ", overall_values, "\n"),
    sep = ""
  )

  if (is.null(x$groups)) {
    return(invisible(x))
  }

  cat("\nBy group:\n")
  groups <- x$groups
  groups_display <- data.frame(
    samples = format(groups$sample_count),
    `observed features` = format_change(
      groups$observed_feature_count_before,
      groups$observed_feature_count_after
    ),
    `unassigned reads` = format_share(
      groups$unassigned_read_count,
      groups$read_count,
      groups$unassigned_read_fraction
    ),
    row.names = rownames(groups),
    check.names = FALSE
  )
  print(groups_display, right = FALSE)

  invisible(x)
}

format_share <- function(part, whole, fraction) {
  paste0(
    format(part),
    " of ",
    format(whole),
    " (",
    format(round(100 * fraction, 1), nsmall = 1),
    "%)"
  )
}


#' Convert a taxonomy grouping summary to a data frame
#'
#' Flattens the per-group table of a taxonomy grouping summary, moving the
#' group labels into a column, for joining and plotting.
#'
#' @param x A `micropraxis_taxonomy_grouping_summary` object, as returned by
#'   [taxonomy_grouping_summary()].
#'
#' @param row.names Provide row names for the output data frame.
#'
#' @param ... Any additional arguments to this function are ignored.
#'
#' @return A data frame with one row per group of samples: a `group` column
#'   with the group label, a `level` column with the taxonomy level, followed
#'   by the columns of the `groups` field of `x`. When `x` was made without
#'   `group_by`, it has the same columns and no rows.
#'
#' @export
as.data.frame.micropraxis_taxonomy_grouping_summary <- function(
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
      level = character(0),
      sample_count = integer(0),
      read_count = numeric(0),
      observed_feature_count_before = integer(0),
      observed_feature_count_after = integer(0),
      unassigned_read_count = numeric(0),
      unassigned_read_fraction = numeric(0)
    )
    rownames(result) <- row.names
    return(result)
  }

  result <- data.frame(
    group = rownames(x$groups),
    level = x$level,
    x$groups,
    row.names = NULL
  )
  rownames(result) <- row.names

  result
}
