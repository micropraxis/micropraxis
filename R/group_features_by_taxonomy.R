group_features_by_taxonomy <- function(x, level) {
  assert_data_type(x, allowed = "counts", call = "group_features_by_taxonomy")

  refute_features_grouped_by_taxonomy(
    x$state,
    call = "group_features_by_taxonomy"
  )

  taxonomy_level_names <- colnames(x$taxonomy)

  if (is.null(level)) {
    stop_assertion("`level` must not be NULL")
  }

  if (is.na(level)) {
    stop_assertion("`level` must not be NA")
  }

  if (level %not_in% taxonomy_level_names) {
    stop_assertion("`level` must be present in the taxonomy")
  }

  # NOTE: we're pretty much trusting that the user has provided a sensible
  # taxonomy.

  # TODO: for now, assume we can use the columns as is, what we really need is
  # to cat all previous columns and create a derived column to avoid "bubbles"
  # in the taxonomy.

  # TODO: also assumes that taxonomy colnames are unique

  column_index <- which(level == taxonomy_level_names)
  if (column_index < 1) {
    stop_internal("column_index should be >= 1")
  }
  keep_these_columns <- seq_len(column_index)

  # This will be features X 1:column_index taxonomy cols
  feature_ranks <- x$taxonomy[, keep_these_columns, drop = FALSE] |>
    # for each row, "paste" those taxonomy columns to get a non-bubble rank
    apply(1, paste0, collapse = ";")

  unique_ranks <- feature_ranks |> unique()

  # TODO: what to do about factors?
  # TODO: what about NAs?s

  grouped_counts <- sapply(unique_ranks, function(rank) {
    keep_these_columns <- feature_ranks == rank
    # TODO: double check group by samples to make sure we have drop = FALSE

    # Rows are samples, columns are the features with the given rank
    # So rowSums gives the total count for each sample across all features with the targeted rank.
    x$counts[, keep_these_columns, drop = FALSE] |> rowSums()
  })

  # Internal consistency check
  if (any(colnames(grouped_counts) != unique_ranks)) {
    stop_internal("grouped counts columns should equal unique ranks")
  }
  if (any(rownames(grouped_counts) != x$sample_ids)) {
    stop_internal("grouped count rownames should be the sample IDs")
  }

  # Should we use the user-facing micropraxis function here to ensure things are
  # consistent?
  new_x <- x
  new_x$counts <- grouped_counts
  new_x$feature_ids <- colnames(grouped_counts)
  new_x$provenance <- x$provenance |>
    append_step(step = "group_features_by_taxonomy", args = list(level = level))
  # TODO: This is a good example of why it would be nice to have setters....
  new_x$state$features_grouped_by_taxonomy_level <- level

  new_x
}
