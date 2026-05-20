# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Handles checking the user's column specification. Converts it to something we
# can use to select columns. Handles "tidy eval" style arguments as well.
column_specification <- function(df, column) {
  if (!is.character(column)) {
    stop_assertion("column must be a string or symbol/name")
  }

  if (length(column) != 1) {
    stop_assertion("column must be a single string or symbol/name")
  }

  if (column %not_in% colnames(df)) {
    stop_assertion("column must be a present in the data")
  }

  column
}

#' Group samples by a column in the sample data
#'
#' Groups the samples by summing the counts for each group.
#'
#' @param x An `mpd` object
#'
#' @param by The column to group by. Only a single column is accepted.
#'
#' @export
#'
group_samples <- function(x, by) {
  validate_mpd(x)

  assert_data_type(x, allowed = "counts", call = "group_samples")

  refute_grouped(x$state, call = "group_samples")

  # This will throw if the column spec is bad
  column_spec <- column_specification(x$sample_data, by)

  if (length(column_spec) != 1) {
    stop_internal("length of column_spec should have been 1")
  }

  if (is.factor(x$sample_data[, column_spec])) {
    unique_values <- levels(x$sample_data[, column_spec])
  } else {
    # We explicitly do NOT sort, since sorting is locale dependent and therefore
    # not reproducible. Similar to why we don't add factors ourselves and let
    # users manage that.
    unique_values <- x$sample_data[, column_spec] |>
      stats::na.omit() |>
      unique()
  }

  grouped_counts <- t(sapply(unique_values, function(value) {
    keep_these_samples <- x$sample_data[, column_spec] == value

    result <- colSums(
      x$counts[keep_these_samples, , drop = FALSE],
      na.rm = TRUE
    )
    result
  }))

  # Internal consistency checks
  if (is.null(colnames(grouped_counts))) {
    stop_internal("grouped counts should have had colnames")
  }
  if (is.null(rownames(grouped_counts))) {
    stop_internal("grouped counts should have had rownames")
  }
  if (any(colnames(grouped_counts) != x$feature_ids)) {
    stop_internal("grouped counts colnames should equal x$feature_ids")
  }
  if (any(rownames(grouped_counts) != unique_values)) {
    stop_internal(
      "grouped counts rownames should equal unique_values for the colspec"
    )
  }

  # We're assuming the column spec is only a single column, so we only need to
  # put in a single column here.
  if (is.factor(x$sample_data[, column_spec])) {
    X <- factor(
      rownames(grouped_counts),
      levels = levels(x$sample_data[, column_spec])
    )
  } else {
    # This looks odd, but the "sample names" are now the unique values/levels
    # from that variable.
    X <- rownames(grouped_counts)
  }
  new_sample_data <- data.frame(
    X = X,
    row.names = rownames(grouped_counts)
  ) |>
    `colnames<-`(column_spec)

  new_x <- new_mpd(
    counts = grouped_counts,
    sample_data = new_sample_data,
    taxonomy = x$taxonomy,
    sample_ids = unique_values,
    feature_ids = x$feature_ids,
    state = x$state,
    provenance = x$provenance |>
      append_step(step = "group_samples", args = list(by = column_spec))
  )
  new_x$state$grouped_by <- column_spec

  new_x |> audit_mpd()
}
