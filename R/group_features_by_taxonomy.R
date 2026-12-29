# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Group features by taxonomy
#'
#' @param x A `micropraxis` object.
#' @param level The taxonomy level to group by, a single column name of the
#'   taxonomy.
#'
#' @details
#' At least two groups must remain, so an error is raised if every feature
#' shares the same path down to `level`.
#'
#' Features are grouped by their full taxonomy path from the first level down
#' to `level`, not by the name at `level` alone. A name that appears under
#' different parents, such as a genus name shared by two phyla, therefore gives
#' separate groups.
#'
#' Each group's feature ID is its path joined with `;`, for example
#' `"Bacteria;Bacteroidota;Bacteroides"`. Names in the levels being grouped must
#' therefore not contain `;`; an error is raised if they do. Levels below
#' `level` are dropped and are not checked.
#'
#' `NA` entries mean no assignment was made at that level (see the
#' `unassigned_taxonomy_labels` argument of [micropraxis()]). They are grouped
#' like any other value along the path, so `NA` under different parents gives
#' different groups, and features are never dropped for being unassigned. In
#' the feature IDs `NA` is written as `NA` (for example
#' `"Bacteria;Bacillota;NA"`); the grouped taxonomy keeps it as `NA`. An error
#' is raised if the levels being grouped contain both `NA` and the text `"NA"`,
#' since the two would be merged.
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
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)
  assert_data_type(x, allowed = "counts", call = user_call)

  refute_features_grouped_by_taxonomy(
    attr(x, "micropraxis_state", exact = TRUE),
    call = user_call
  )

  feature_ranks <- taxonomy_group_ids(x$taxonomy, level, call = user_call)

  unique_ranks <- feature_ranks |> unique()

  # Checked here rather than left to audit_dataset(), which would report it as
  # a package bug: the taxonomy alone decides how many groups there are.
  if (length(unique_ranks) < 2) {
    stop_argument(
      paste0(
        "grouping at level \"",
        level,
        "\" leaves a single feature, but at least two are required; ",
        "group at a lower level"
      ),
      call = user_call
    )
  }

  grouped_counts <- sapply(unique_ranks, function(rank) {
    keep_these_columns <- feature_ranks == rank

    # Rows are samples, columns are the features with the given rank
    #
    # So rowSums gives the total count for each sample across all features with
    # the targeted rank.
    #
    # Counts are validated as finite, so rowSums() needs no na.rm.
    x$counts[, keep_these_columns, drop = FALSE] |> rowSums()
  })

  # With a single sample, sapply() simplifies to a plain vector rather than a
  # one-row matrix, so build the matrix explicitly.
  grouped_counts <- matrix(
    grouped_counts,
    nrow = sample_count(x),
    dimnames = list(sample_ids(x), unique_ranks)
  )

  # Internal consistency check
  if (any(colnames(grouped_counts) != unique_ranks)) {
    stop_internal(
      "grouped counts columns should equal unique ranks",
      call = user_call
    )
  }
  if (any(rownames(grouped_counts) != sample_ids(x))) {
    stop_internal(
      "grouped count rownames should be the sample IDs",
      call = user_call
    )
  }

  new_feature_ids <- colnames(grouped_counts)

  # Should we use the user-facing micropraxis function here to ensure things are
  # consistent?
  new_x <- x
  new_x$counts <- grouped_counts
  attr(new_x, "micropraxis_feature_ids") <- new_feature_ids

  # Each group's taxonomy is its first feature's original row. Splitting the IDs
  # back apart instead would turn NA into the text "NA" and drop trailing empty
  # names.
  new_taxonomy <- x$taxonomy[
    match(new_feature_ids, feature_ranks),
    seq_len(match(level, colnames(x$taxonomy))),
    drop = FALSE
  ]
  rownames(new_taxonomy) <- new_feature_ids

  new_x$taxonomy <- new_taxonomy

  new_x <- add_step(
    new_x,
    step = "group_features_by_taxonomy",
    arguments = list(level = level),
    call = match.call()
  )
  state <- attr(new_x, "micropraxis_state", exact = TRUE)
  state$features_grouped_by_taxonomy_level <- level
  attr(new_x, "micropraxis_state") <- state

  audit_dataset(new_x)

  new_x
}


# Maps each feature to the ID of the group group_features_by_taxonomy() puts it
# in at `level`: its taxonomy path down to `level`, joined with ";". Returns a
# character vector named by feature ID.
#
# Kept separate from group_features_by_taxonomy() so that code reporting on a
# grouping uses the same mapping and can never disagree with what grouping
# does. It also checks `level` and the taxonomy, so every user of the mapping
# rejects the same inputs, naming `call`.
taxonomy_group_ids <- function(taxonomy, level, call) {
  taxonomy_level_names <- colnames(taxonomy)

  # Checked as a whole before the lookup: a vector would fail inside `if` with
  # a base R error, and a number would only be reported as a missing level.
  if (!is.character(level) || length(level) != 1 || is.na(level)) {
    stop_argument(
      "`level` must be a single taxonomy level name",
      call = call
    )
  }

  if (level %not_in% taxonomy_level_names) {
    stop_argument(
      "`level` must be present in the taxonomy",
      call = call
    )
  }

  # NOTE: we're pretty much trusting that the user has provided a sensible
  # taxonomy.

  column_index <- which(level == taxonomy_level_names)
  if (column_index < 1) {
    stop_internal("column_index should be >= 1", call = call)
  }
  keep_these_columns <- seq_len(column_index)

  # This will be features X 1:column_index taxonomy cols
  reduced_taxonomy <- taxonomy[, keep_these_columns, drop = FALSE]

  # NA is pasted into the feature IDs as "NA", so it would merge with the text
  # "NA". The constructor turns "NA" into NA by default, so this only happens if
  # the user took "NA" out of unassigned_taxonomy_labels.
  if (anyNA(reduced_taxonomy) && any(reduced_taxonomy == "NA", na.rm = TRUE)) {
    stop_argument(
      paste0(
        "taxonomy up to level \"",
        level,
        "\" contains both NA and the text \"NA\", which would be merged; ",
        "recreate the dataset with \"NA\" in unassigned_taxonomy_labels, ",
        "or rename the \"NA\" entries"
      ),
      call = call
    )
  }

  # The separator is fixed so that feature IDs do not depend on the data. A name
  # containing it would make IDs ambiguous ("a;" + "b" and "a" + ";b" both give
  # "a;;b"), merging different paths, so such names are rejected instead.
  separator <- ";"
  names_with_separator <- unique(
    reduced_taxonomy[grepl(separator, reduced_taxonomy, fixed = TRUE)]
  )
  if (length(names_with_separator) > 0) {
    shown <- 3
    stop_argument(
      paste0(
        "taxonomy names up to level \"",
        level,
        "\" must not contain \";\", which separates levels in the grouped ",
        "feature IDs; found ",
        paste0(
          "\"",
          utils::head(names_with_separator, shown),
          "\"",
          collapse = ", "
        ),
        if (length(names_with_separator) > shown) {
          paste0(", and ", length(names_with_separator) - shown, " more")
        },
        ". This often means a full taxonomy string was not split into one ",
        "column per level"
      ),
      call = call
    )
  }

  reduced_taxonomy |>
    # for each row, "paste" those taxonomy columns to get a non-bubble rank
    apply(1, paste0, collapse = separator)
}
