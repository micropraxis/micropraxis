# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Describe the per-sample metrics within each group of samples
#'
#' Summarizes the distribution, across the samples of each group, of the
#' per-sample metrics of [sample_statistics()], plus `observed_sparsity`.
#'
#' `sparsity` is relative to all features in `x` as it is when this function is
#' called. `observed_sparsity` is relative only to the features observed in at
#' least one sample of the group, so it leaves out features the whole group
#' lacks (see `absence` in [group_overview()]).
#'
#' @inheritParams group_overview
#'
#' @return A data frame with one row per group and metric, with these columns:
#'   \describe{
#'     \item{`group`}{The group label. Groups are in the order described for
#'       `group_by`.}
#'     \item{`metric`}{The per-sample metric, in this order within each group:
#'       `read_count`, `feature_count`, and `sparsity`, as in
#'       [sample_statistics()], then `observed_sparsity`.}
#'     \item{`minimum`, `first_quartile`, `median`, `mean`, `third_quartile`,
#'       `maximum`, `standard_deviation`}{The distribution of the metric across
#'       the samples of the group. The quartiles are those of [quantile()] with
#'       its default method. `standard_deviation` is `NA` for a group with one
#'       sample.}
#'   }
#'   The rows are not named, since each stands for a group and metric pair.
#'
#' @seealso [group_overview()] for group sizes and totals.
#'
#' @examples
#' x <- do.call(micropraxis, moving_pictures)
#' group_statistics(x, group_by = "body_site")
#'
#' @export
#'
group_statistics <- function(x, group_by) UseMethod("group_statistics")

#' @rdname group_statistics
#' @export
#'
group_statistics.default <- function(x, group_by) {
  stop_dispatch(
    generic = "group_statistics",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname group_statistics
#' @export
#'
group_statistics.micropraxis_dataset <- function(x, group_by) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)
  assert_data_type(x, allowed = "counts", call = user_call)
  groups <- sample_groups(x$sample_data, group_by, call = user_call)

  do_group_statistics(x$counts, groups)
}

# Every group passed here has at least one sample, and every sample of a
# dataset has a non-zero count, so each group observes at least one feature and
# observed_sparsity never divides by zero.
do_group_statistics <- function(counts, groups) {
  group_counts <- split_counts_by_group(counts, groups)

  rows <- lapply(names(group_counts), function(group) {
    counts_in_group <- group_counts[[group]]
    observed_features <- colSums(counts_in_group > 0) > 0

    per_sample <- do_sample_statistics(counts_in_group)
    per_sample$observed_sparsity <- unname(
      rowSums(counts_in_group[, observed_features, drop = FALSE] == 0) /
        sum(observed_features)
    )

    summaries <- t(vapply(per_sample, describe_distribution, numeric(7)))

    data.frame(
      group = group,
      metric = colnames(per_sample),
      summaries,
      row.names = NULL
    )
  })

  do.call(rbind, rows)
}

describe_distribution <- function(values) {
  quartiles <- stats::quantile(values, probs = c(0.25, 0.75), names = FALSE)

  c(
    minimum = min(values),
    first_quartile = quartiles[[1]],
    median = stats::median(values),
    mean = mean(values),
    third_quartile = quartiles[[2]],
    maximum = max(values),
    standard_deviation = stats::sd(values)
  )
}
