# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Describe the counts of each group of samples
#'
#' Reports, for each group of samples, its size, its total reads, and how many
#' features it contains. Use it for the group sizes that reporting guidelines
#' ask for.
#'
#' `absence` is the fraction of features that are zero in every sample of a
#' group. It is the part of the group's mean per-sample `sparsity` (see
#' [group_statistics()]) that is shared by the whole group. It tends to shrink
#' as groups get larger, since each added sample can observe more features, so
#' take care when comparing groups of very different sizes. All quantities
#' describe `x` as it is when this function is called.
#'
#' @param x A dataset of counts.
#' @param group_by The name of a sample data column. Each distinct value is a
#'   group. Groups are in factor level order for a factor, with unused levels
#'   left out, and otherwise in sorted order. The column must not contain `NA`;
#'   remove those samples first with [filter_samples()].
#'
#' @return A data frame with one row per group, with the group labels as row
#'   names and these columns:
#'   \describe{
#'     \item{`sample_count`}{Number of samples in the group.}
#'     \item{`read_count`}{Total reads across the samples in the group.}
#'     \item{`observed_feature_count`}{Number of features with a non-zero
#'       count in at least one sample of the group.}
#'     \item{`absent_feature_count`}{Number of features with a zero count in
#'       every sample of the group.}
#'     \item{`absence`}{Fraction of features absent from the group.}
#'   }
#'
#' @seealso [group_statistics()] for the distribution of per-sample metrics
#'   within each group.
#'
#' @examples
#' x <- do.call(micropraxis, moving_pictures)
#' group_overview(x, group_by = "body_site")
#'
#' @export
#'
group_overview <- function(x, group_by) UseMethod("group_overview")

#' @rdname group_overview
#' @export
#'
group_overview.default <- function(x, group_by) {
  stop_dispatch(
    generic = "group_overview",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname group_overview
#' @export
#'
group_overview.micropraxis_dataset <- function(x, group_by) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)
  assert_data_type(x, allowed = "counts", call = user_call)
  groups <- sample_groups(x$sample_data, group_by, call = user_call)

  do_group_overview(x$counts, groups)
}

# Takes a plain count matrix and a factor of groups (see sample_groups()), so
# the comparison of two datasets can reuse it. Every level of `groups` gets a
# row, including a level with no samples, which observes no features.
do_group_overview <- function(counts, groups) {
  group_counts <- split_counts_by_group(counts, groups)

  observed_feature_counts <- vapply(
    group_counts,
    function(counts_in_group) sum(colSums(counts_in_group > 0) > 0),
    integer(1)
  )
  absent_feature_counts <- ncol(counts) - observed_feature_counts

  data.frame(
    sample_count = unname(vapply(group_counts, nrow, integer(1))),
    read_count = unname(vapply(group_counts, sum, numeric(1))),
    observed_feature_count = unname(observed_feature_counts),
    absent_feature_count = unname(absent_feature_counts),
    absence = unname(absent_feature_counts / ncol(counts)),
    row.names = levels(groups)
  )
}
