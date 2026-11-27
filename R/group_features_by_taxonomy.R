# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# TODO: this function should use the getters/setters for the `x` data structure

#' Group features by taxonomy
#'
#' @param x A `micropraxis` object.
#' @param level The taxonomy level to group by.
#'
#' @return A `micropraxis` object with features grouped by taxonomy.
#'
#' @export
#'
group_features_by_taxonomy <- function(x, level) {
  UseMethod("group_features_by_taxonomy")
}

#' @rdname group_features_by_taxonomy
#' @export
group_features_by_taxonomy.default <- function(x, level) {
  stop_dispatch(
    generic = "group_features_by_taxonomy",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname group_features_by_taxonomy
#' @export
group_features_by_taxonomy.micropraxis_dataset <- function(x, level) {
  validate_dataset(x)
  assert_data_type(x, allowed = "counts", call = "group_features_by_taxonomy")

  refute_features_grouped_by_taxonomy(
    attr(x, "micropraxis_state", exact = TRUE),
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

  # TODO: also assumes that taxonomy colnames are unique

  column_index <- which(level == taxonomy_level_names)
  if (column_index < 1) {
    stop_internal("column_index should be >= 1")
  }
  keep_these_columns <- seq_len(column_index)

  # This will be features X 1:column_index taxonomy cols
  reduced_taxonomy <- x$taxonomy[, keep_these_columns, drop = FALSE]

  try <- 0
  MAX_TRIES <- 10
  separator <- ";"

  contains_separator <- function(sep) {
    any(grepl(
      pattern = sep,
      x = reduced_taxonomy,
      fixed = TRUE,
      useBytes = TRUE
    ))
  }

  while (contains_separator(separator)) {
    try <- try + 1
    separator <- paste0(separator, ";", collapse = "")

    # Try 10 times. If there are more than that, the user may be trolling us, so just
    # throw.
    if (try > MAX_TRIES) {
      stop_assertion(
        "There are more than 10 `;` in a row in your taxonomy data"
      )
    }
  }

  feature_ranks <- reduced_taxonomy |>
    # for each row, "paste" those taxonomy columns to get a non-bubble rank
    apply(1, paste0, collapse = separator)

  unique_ranks <- feature_ranks |> unique()

  grouped_counts <- sapply(unique_ranks, function(rank) {
    keep_these_columns <- feature_ranks == rank

    # Rows are samples, columns are the features with the given rank
    #
    # So rowSums gives the total count for each sample across all features with
    # the targeted rank.
    #
    # TODO: na.rm = TRUE is present in the group samples
    x$counts[, keep_these_columns, drop = FALSE] |> rowSums()
  })

  # Internal consistency check
  if (any(colnames(grouped_counts) != unique_ranks)) {
    stop_internal("grouped counts columns should equal unique ranks")
  }
  if (any(rownames(grouped_counts) != sample_ids(x))) {
    stop_internal("grouped count rownames should be the sample IDs")
  }

  new_feature_ids <- colnames(grouped_counts)

  # Should we use the user-facing micropraxis function here to ensure things are
  # consistent?
  new_x <- x
  new_x$counts <- grouped_counts
  attr(new_x, "micropraxis_feature_ids") <- new_feature_ids

  splits <- strsplit(x = new_feature_ids, split = separator, fixed = TRUE)

  # Assert all elements have the same length
  if (length(unique(lengths(splits))) != 1) {
    stop_internal("all elements of splits should have the same length")
  }

  # Convert to matrix
  new_taxonomy <- do.call(rbind, splits)
  rownames(new_taxonomy) <- new_feature_ids
  if (ncol(new_taxonomy) != ncol(reduced_taxonomy)) {
    stop_internal(
      "new taxonomy should have the same number of columns as reduced taxonomy"
    )
  }
  colnames(new_taxonomy) <- colnames(reduced_taxonomy)

  new_x$taxonomy <- new_taxonomy

  new_x <- add_step(
    new_x,
    step = "group_features_by_taxonomy",
    args = list(level = level),
    call = match.call()
  )
  # TODO: This is a good example of why it would be nice to have setters....
  state <- attr(new_x, "micropraxis_state", exact = TRUE)
  state$features_grouped_by_taxonomy_level <- level
  attr(new_x, "micropraxis_state") <- state

  new_x |> audit_dataset()
}
