# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal dataset constructor. Does no validation.
new_dataset <- function(
  counts,
  sample_data,
  taxonomy,
  sample_ids,
  feature_ids,
  state,
  provenance
) {
  new_micropraxis_object(
    list(
      counts = counts,
      sample_data = sample_data,
      taxonomy = taxonomy
    ),
    class = "micropraxis_dataset",
    attributes = list(
      # Sample and Feature IDs are stored explicitly so that we can ensure no
      # operations mess them up, drop them unexpectedly, etc.
      micropraxis_sample_ids = sample_ids,
      micropraxis_feature_ids = feature_ids,
      micropraxis_state = state,
      micropraxis_provenance = provenance
    )
  )
}

# Internal helper that subsets a dataset by sample and feature, keeping counts,
# sample_data, taxonomy, and the stored IDs consistent. `keep_samples` and
# `keep_features` are full-length logical vectors (all TRUE for a margin that is
# not being subset). Callers own all validation of the vectors and any
# empty-margin policy. State and provenance are left untouched.
#
# Precondition: taxonomy rows are in the same order as the feature IDs.
subset_dataset <- function(x, keep_samples, keep_features) {
  filtered_counts <- x$counts[keep_samples, keep_features, drop = FALSE]

  filtered_x <- x
  filtered_x$counts <- filtered_counts
  filtered_x$sample_data <- x$sample_data[keep_samples, , drop = FALSE]

  if (!is.null(x$taxonomy)) {
    # Taxonomy is filtered by row, not column
    filtered_x$taxonomy <- x$taxonomy[keep_features, , drop = FALSE]
  }

  if (is.null(rownames(filtered_counts))) {
    stop_internal("filtered_counts had no rownames")
  }

  if (is.null(colnames(filtered_counts))) {
    stop_internal("filtered_counts had no colnames")
  }

  attr(filtered_x, "micropraxis_sample_ids") <- rownames(filtered_counts)
  attr(filtered_x, "micropraxis_feature_ids") <- colnames(filtered_counts)

  filtered_x
}

#' Print method for `micropraxis_dataset` objects.
#'
#' @rdname print
#' @export
#'
print.micropraxis_dataset <- function(x, ...) {
  check_object_version(x, call = quote(print(x)))
  cat(
    "A micropraxis dataset:\n",
    # Data message
    "     count data -- ",
    sample_count(x),
    " samples, ",
    feature_count(x),
    " features\n",
    # Sample data message
    "    sample data -- ",
    ncol(x$sample_data),
    " variables\n",
    # Taxonomy data message
    "  taxonomy data -- ",
    if (is.null(x$taxonomy)) "none" else "present",
    "\n",
    sep = ""
  )
  invisible(x)
}

check_taxonomy_table <- function(taxonomy, stop_fn) {
  if (is.null(taxonomy)) {
    # Taxonomy is allowed to be null. Don't check anything else in this case.
    taxonomy
  } else {
    if (is.null(colnames(taxonomy))) {
      stop_fn("taxonomy levels must be named")
    }

    if (is.null(rownames(taxonomy))) {
      stop_fn("features in the taxonomy must be named")
    }

    if (anyDuplicated(colnames(taxonomy))) {
      stop_fn("taxonomy levels must be unique")
    }

    if (!is.character(taxonomy)) {
      stop_fn("taxonomy must contain only character data")
    }

    # All good
    taxonomy
  }
}

# Replaces taxonomy entries that exactly match one of `unassigned_labels` with
# NA, so that downstream code has a single representation of "no assignment"
# and never confuses a placeholder string with a real taxon name. Returns a
# matrix, the form the validator stores anyway.
mark_unassigned_taxonomy <- function(taxonomy, unassigned_labels, call) {
  taxonomy <- as.matrix(taxonomy)

  # Assigning NA_character_ would coerce a non-character matrix to character
  # and hide it from the validator, which rejects it.
  if (!is.character(taxonomy)) {
    return(taxonomy)
  }

  taxonomy[taxonomy %in% unassigned_labels] <- NA_character_

  # Entries that are only a rank prefix (Greengenes "g__") mark an empty rank,
  # but they are left as names unless the user lists them. Warn, because
  # grouping would otherwise treat "g__" as a genus called "g__", which is
  # almost never what the user wants.
  prefix_only <- unique(
    taxonomy[grepl("^[a-z]__$", taxonomy, useBytes = TRUE)]
  )
  if (length(prefix_only) > 0) {
    warn_micropraxis(
      paste0(
        "taxonomy contains entries that are only a rank prefix (",
        paste0("\"", prefix_only, "\"", collapse = ", "),
        "); they are kept as taxon names. To treat them as unassigned, add ",
        "them to unassigned_taxonomy_labels"
      ),
      call = call
    )
  }

  taxonomy
}

# Validates `unassigned_taxonomy_labels`. An empty vector is allowed and means
# no entry is treated as unassigned. NA is rejected: missing entries are
# already unassigned, so listing NA would suggest it does something.
check_unassigned_taxonomy_labels <- function(value, call) {
  if (!is.character(value) || anyNA(value)) {
    stop_assertion(
      "unassigned_taxonomy_labels must be a character vector with no NA values",
      call = call
    )
  }
  invisible(value)
}


# Shared invariant checks for datasets. stop_fn is called with a single
# message string; callers pass stop_assertion (user context) or stop_internal
# (post-transform audit context) to control which error class is thrown.
#
# The whole point of this indirection is to ensure that the user is presented
# with clear and actionable error messages. That is, we don't want the user to
# think they did something wrong if it is an internal error.
#
# TODO: we want to collect all errors and show them all to the user
check_dataset_fields <- function(x, stop_fn) {
  # TODO: need to check the taxonomy table

  if (!inherits(x, "micropraxis_dataset")) {
    stop_fn("x must be a micropraxis_dataset object")
  }

  counts <- x$counts
  sample_data <- x$sample_data
  sample_ids <- attr(x, "micropraxis_sample_ids", exact = TRUE)
  feature_ids <- attr(x, "micropraxis_feature_ids", exact = TRUE)

  # Type checks --------------------------------------------------------------

  if (!is.matrix(counts)) {
    stop_fn("counts must be a matrix")
  }

  if (!is.data.frame(sample_data)) {
    stop_fn("sample_data must be a data frame")
  }

  if (!is.character(sample_ids) || anyNA(sample_ids)) {
    stop_fn("sample_ids must be a non-NA character vector")
  }

  if (!is.character(feature_ids) || anyNA(feature_ids)) {
    stop_fn("feature_ids must be a non-NA character vector")
  }

  # Structure checks ---------------------------------------------------------

  if (nrow(counts) == 0 || ncol(counts) == 0) {
    stop_fn("counts must be non-empty")
  }

  if (ncol(counts) < 2) {
    stop_fn("counts must contain at least two features")
  }

  if (storage.mode(counts) != "double") {
    stop_fn("counts must have storage mode double")
  }

  # Pretty sure I can use is.finite to check for all the naughty things including NA.
  if (!all(is.finite(counts))) {
    stop_fn("counts must contain only finite values")
  }

  if (anyDuplicated(sample_ids) > 0) {
    stop_fn("sample_ids must be unique")
  }

  if (anyDuplicated(feature_ids) > 0) {
    stop_fn("feature_ids must be unique")
  }

  if (ncol(sample_data) < 1) {
    stop_fn("sample_data must have at least one column")
  }

  if (data_type(x) == "counts") {
    # Only non-negativity is required, not whole numbers: zero replacement
    # legitimately leaves fractional values in a counts table.
    if (any(counts < 0)) {
      stop_fn(
        paste0(
          "counts must not contain negative values; found ",
          sum(counts < 0),
          " negative value(s)"
        )
      )
    }

    samples_with_all_zeros <- zero_count_samples(counts)
    if (length(samples_with_all_zeros) > 0) {
      msg <- paste(
        "counts must contain at least one non-zero value per sample. ",
        "sample indices with all zeros:",
        paste(samples_with_all_zeros, collapse = ", ")
      )
      stop_fn(msg)
    }

    features_with_all_zeroes <- zero_count_features(counts)
    if (length(features_with_all_zeroes) > 0) {
      msg <- paste(
        "counts must contain at least one non-zero value per feature. ",
        "feature indices with all zeros:",
        paste(features_with_all_zeroes, collapse = ", ")
      )
      stop_fn(msg)
    }
  }

  # Taxonomy checks ----------------------------------------------------------

  # Users are allowed to pass taxonomy info as a data frame. It's convenient for
  # the user to do so. So we convert to matrix first and then check it.

  if (!is.null(x$taxonomy)) {
    x$taxonomy <- as.matrix(x$taxonomy)
  }

  check_taxonomy_table(x$taxonomy, stop_fn)

  # Cross-field consistency checks -------------------------------------------

  if (length(sample_ids) != nrow(counts)) {
    stop_fn("length of sample_ids must equal nrow(counts)")
  }

  if (length(sample_ids) != nrow(sample_data)) {
    stop_fn("length of sample_ids must equal nrow(sample_data)")
  }

  if (length(feature_ids) != ncol(counts)) {
    stop_fn("length of feature_ids must equal ncol(counts)")
  }

  if (!identical(rownames(counts), sample_ids)) {
    stop_fn("rownames(counts) must be identical to sample_ids")
  }

  if (!identical(rownames(sample_data), sample_ids)) {
    stop_fn("rownames(sample_data) must be identical to sample_ids")
  }

  if (!identical(colnames(counts), feature_ids)) {
    stop_fn("colnames(counts) must be identical to feature_ids")
  }

  if (!is.null(x$taxonomy) && !identical(rownames(x$taxonomy), feature_ids)) {
    stop_fn("rownames(x$taxonomy) must be identical to feature_ids")
  }

  # State checks -------------------------------------------------------------

  check_state_fields(
    attr(x, "micropraxis_state", exact = TRUE),
    stop_fn = stop_fn
  )

  # All good! ----------------------------------------------------------------

  x
}

# Called from micropraxis() to validate user-supplied inputs.
# Throws assertion_error on failure.
#
# That is, the user has provided data that triggers one of these errors, so show
# them an assertion error.
#
# `call` is the user's call to the public function, which the errors name.
validate_dataset <- function(x, call) {
  # An object from another major may have a different structure, so check its
  # version before its fields: a field error would hide the real cause.
  check_object_version(x, call = call)
  check_dataset_fields(
    x,
    stop_fn = function(message) stop_assertion(message, call = call)
  )
}

# Called at the end of transform functions to verify the package produced a
# well-formed object. Throws internal_error on failure, indicating a bug.
#
# That is, we the package developers have made some mistake, or something else
# unexpected has happened, so show the users an internal error.
audit_dataset <- function(x) {
  audit_object_version(x)
  check_dataset_fields(x, stop_fn = stop_internal)
}


# Validates that a flag argument is a single non-NA logical.
check_flag <- function(value, name, call) {
  if (!is.logical(value) || length(value) != 1 || is.na(value)) {
    stop_assertion(
      paste0(name, " must be a single TRUE or FALSE"),
      call = call
    )
  }
  invisible(value)
}

# Builds one line of the "empty margins" error. Long ID lists are truncated
# since tables can have thousands of empty features.
describe_empty_ids <- function(kind, ids, argument, shown = 10) {
  listed <- paste(utils::head(ids, shown), collapse = ", ")
  if (length(ids) > shown) {
    listed <- paste0(listed, ", and ", length(ids) - shown, " more")
  }
  paste0(
    length(ids),
    " all-zero ",
    kind,
    " (",
    listed,
    "); pass `",
    argument,
    " = TRUE` to drop them"
  )
}

#' Constructor for micropraxis datasets.
#'
#' Creates a validated micropraxis dataset. `counts` must have row names
#' (sample IDs) and column names (feature IDs). If supplied, `sample_data` must
#' describe the same samples as are present in `counts`. The rows of
#' `sample_data` will be reordered, with a message, to match the ordering in
#' `counts`. The `taxonomy` data is handled the same way: its row names (feature
#' IDs) must match the column names of `counts`, and its rows will be reordered,
#' with a message, when necessary to match the order in `counts`.
#'
#' @param counts A numeric matrix (samples x features) or a data frame
#'   that can be coerced to one. Row names are treated as sample IDs;
#'   column names as feature IDs. Values must be finite and non-negative. They
#'   need not be whole numbers, so counts that have already had zeros replaced
#'   are accepted.
#'
#' @param sample_data A data frame with one row per sample, or `NULL`. When
#'   `NULL` a minimal data frame containing only a `sample_id` column is
#'   created automatically.
#'
#' @param taxonomy A data frame or character matrix with one row per feature and
#' one column per taxonomy level, or `NULL`. Row names are the feature IDs and
#' must match the column names of `counts`; rows will be reordered to match the
#' order of the `counts` table, with a message, when necessary. Column names
#' (the taxonomy levels) are required and must be unique. `NA` entries mean no
#' assignment was made at that level; see `unassigned_taxonomy_labels`.
#'
#' @param unassigned_taxonomy_labels A character vector of taxonomy entries that
#' mean no assignment was made at that level. Entries of `taxonomy` that exactly
#' match one of these (case-sensitive, whole entry) are replaced by `NA`. The
#' default, `c("", "NA")`, covers empty strings and the text `"NA"`. Use
#' `character(0)` to keep every entry as written. Taxonomies from other tools
#' often use other placeholders, which you can add here, for example:
#'   \itemize{
#'     \item Case or spelling variants such as `"na"`, `"N/A"`, or `"none"`.
#'     \item Classifier labels for unclassified features such as `"Unassigned"`
#'       (QIIME 2) or `"unclassified"`.
#'     \item Empty rank prefixes such as `"g__"` or `"s__"` (Greengenes). A
#'       warning is given when entries like these are present but not listed,
#'       since otherwise `"g__"` would be kept as the name of a genus.
#'   }
#' Only exact matches are replaced. Labels that carry information about the
#' parent, such as `"unclassified_Bacillota"` or `"uncultured bacterium"`, are
#' kept as names unless you list them. They need not be listed for
#' [group_features_by_taxonomy()] to keep features with different parents
#' apart, since it groups by the full path from the top level.
#'
#' @param drop_empty_samples Whether to drop samples whose counts are all zero,
#' along with their `sample_data` rows. The default is `FALSE`, meaning you must
#' deliberately choose to drop them. An error naming this argument is raised if
#' all-zero samples are present otherwise. Independent of `drop_empty_features`.
#' The requirement of at least one sample is checked after dropping.
#'
#' @param drop_empty_features Whether to drop features whose counts are all
#' zero, along with their taxonomy rows. The default is `FALSE`, meaning you
#' must deliberately choose to drop them. An error naming this argument is
#' raised if all-zero features are present otherwise. Independent of
#' `drop_empty_samples`. The requirement of at least two features is checked
#' after dropping.
#'
#' @details
#' Dropped samples and features are not yet listed in provenance, but the
#' recorded call and the original (pre-drop) inputs are.
#'
#' @return An object of class `c("micropraxis_dataset", "micropraxis")` (see
#'   [micropraxis_classes]), a list with these fields:
#'   \describe{
#'     \item{`counts`}{A numeric matrix (storage mode double) with one row per
#'       sample and one column per feature. Row names are the sample IDs and
#'       column names the feature IDs. It holds the data in its current form
#'       and keeps the name `counts` throughout: counts, or after [clr()] the
#'       CLR-transformed counts. Use [data_type()] to tell which.}
#'     \item{`sample_data`}{A data frame with one row per sample, in the same
#'       order as the rows of `counts`, with the sample IDs as row names. When
#'       `sample_data` is `NULL`, it has a single `sample_id` column.}
#'     \item{`taxonomy`}{The taxonomy table as a character matrix, with one row
#'       per feature, in the same order as the columns of `counts`, the feature
#'       IDs as row names, and one column per taxonomy level. Entries matching
#'       `unassigned_taxonomy_labels` are `NA`. `NULL` when no taxonomy was
#'       supplied.}
#'   }
#'   The sample and feature IDs, data type, log base, and provenance are
#'   available with [sample_ids()], [feature_ids()], [data_type()],
#'   [log_base()], and [provenance()].
#'
#' @export
#'
micropraxis <- function(
  counts,
  sample_data = NULL,
  taxonomy = NULL,
  unassigned_taxonomy_labels = c("", "NA"),
  drop_empty_samples = FALSE,
  drop_empty_features = FALSE
) {
  # The user's call, so that errors point at what they wrote.
  user_call <- match.call()

  # Rely on explicit checks rather than isTRUE(), which would silently treat
  # bad arguments as FALSE.
  check_flag(drop_empty_samples, "drop_empty_samples", call = user_call)
  check_flag(drop_empty_features, "drop_empty_features", call = user_call)
  check_unassigned_taxonomy_labels(unassigned_taxonomy_labels, call = user_call)

  # Coerce counts ------------------------------------------------------------

  if (is.data.frame(counts)) {
    counts <- as.matrix(counts)
  }

  if (!is.matrix(counts)) {
    stop_assertion("counts must be a matrix", call = user_call)
  }

  if (ncol(counts) < 2) {
    stop_assertion(
      "counts must contain at least two features",
      call = user_call
    )
  }

  if (!is.numeric(counts)) {
    stop_assertion("counts must be numeric", call = user_call)
  }

  storage.mode(counts) <- "double"

  # Require names on counts --------------------------------------------------

  if (is.null(rownames(counts))) {
    stop_assertion("counts must have row names (sample IDs)", call = user_call)
  }

  if (is.null(colnames(counts))) {
    stop_assertion(
      "counts must have column names (feature IDs)",
      call = user_call
    )
  }

  if (anyDuplicated(rownames(counts))) {
    stop_assertion(
      "counts must have unique sample IDs (rownames)",
      call = user_call
    )
  }

  if (anyDuplicated(colnames(counts))) {
    stop_assertion(
      "counts must have unique feature IDs (colnames)",
      call = user_call
    )
  }

  # Setup canonical IDs ------------------------------------------------------

  # These will be the "source of truth" to ensure names don't get dropped or
  # mangled.
  sample_ids <- rownames(counts)
  feature_ids <- colnames(counts)

  # Setup sample_data -----------------------------------------------------------

  # If user doesn't provide sample_data, we set up a basic sample_data table.
  if (is.null(sample_data)) {
    sample_data <- data.frame(
      sample_id = sample_ids,
      row.names = sample_ids,
      stringsAsFactors = FALSE
    )
  } else {
    # sample_data tables are always stored as data.frames, even if they could be
    # stored as a matrix.
    if (is.matrix(sample_data)) {
      sample_data <- as.data.frame(sample_data)
    }

    if (!setequal(rownames(sample_data), sample_ids)) {
      stop_assertion(
        "sample IDs specified in rownames of sample_data and counts must match",
        call = user_call
      )
    }

    if (!identical(rownames(sample_data), sample_ids)) {
      message_micropraxis(
        "sample_data rows have been reordered to match counts",
        call = user_call
      )
      sample_data <- sample_data[sample_ids, , drop = FALSE]
    }
  }

  # Setup taxonomy -----------------------------------------------------------

  # Taxonomy rows are features, so they are aligned to the counts columns the
  # same way sample_data rows are aligned to the counts rows. Doing it here,
  # before any dropping, also guarantees the positional subsetting in
  # subset_dataset() can never misalign taxonomy and features.
  if (!is.null(taxonomy)) {
    if (is.null(rownames(taxonomy))) {
      stop_assertion(
        "features in the taxonomy must be named",
        call = user_call
      )
    }

    # Checked separately because setequal() would accept duplicated names.
    if (anyDuplicated(rownames(taxonomy))) {
      stop_assertion(
        "taxonomy must have unique feature IDs (rownames)",
        call = user_call
      )
    }

    if (!setequal(rownames(taxonomy), feature_ids)) {
      stop_assertion(
        "feature IDs specified in rownames of taxonomy and counts must match",
        call = user_call
      )
    }

    if (!identical(rownames(taxonomy), feature_ids)) {
      message_micropraxis(
        "taxonomy rows have been reordered to match counts",
        call = user_call
      )
      taxonomy <- taxonomy[feature_ids, , drop = FALSE]
    }
  }

  # Provenance records the taxonomy as supplied, alongside the labels, so the
  # recorded inputs reproduce the dataset.
  supplied_taxonomy <- taxonomy
  if (!is.null(taxonomy)) {
    taxonomy <- mark_unassigned_taxonomy(
      taxonomy,
      unassigned_taxonomy_labels,
      call = user_call
    )
  }

  # Synchronise rownames -----------------------------------------------------

  # This may be a bit paranoid at this point, but make doubly sure that the
  # rownames have survived in tact and are syncronized.
  rownames(counts) <- sample_ids
  rownames(sample_data) <- sample_ids

  # Decide what to drop ------------------------------------------------------

  # These are the same predicates the validator uses. Raw empty rows and columns
  # are independent, so both sets come from the original table, no cascading
  # needed (unlike filter/select functions).
  empty_sample_indices <- zero_count_samples(counts)
  empty_feature_indices <- zero_count_features(counts)

  # Check if there are any zero count features or samples in cases where user
  # did not ask to drop them. These must be reported to the user as errors.
  unwanted_empty <- character(0)
  if (length(empty_sample_indices) > 0 && !drop_empty_samples) {
    unwanted_empty <- c(
      unwanted_empty,
      describe_empty_ids(
        kind = "samples",
        ids = sample_ids[empty_sample_indices],
        argument = "drop_empty_samples"
      )
    )
  }
  if (length(empty_feature_indices) > 0 && !drop_empty_features) {
    unwanted_empty <- c(
      unwanted_empty,
      describe_empty_ids(
        kind = "features",
        ids = feature_ids[empty_feature_indices],
        argument = "drop_empty_features"
      )
    )
  }
  if (length(unwanted_empty) > 0) {
    stop_assertion(
      paste(
        c(
          "counts must not contain all-zero samples or features:",
          unwanted_empty
        ),
        collapse = "\n"
      ),
      call = user_call
    )
  }

  # Create the masks for dropping empty stuff
  keep_samples <- rep(TRUE, times = nrow(counts))
  keep_features <- rep(TRUE, times = ncol(counts))
  if (drop_empty_samples) {
    keep_samples[empty_sample_indices] <- FALSE
  }
  if (drop_empty_features) {
    keep_features[empty_feature_indices] <- FALSE
  }
  drop_anything <- !all(keep_samples) || !all(keep_features)

  # Minimum-size checks happen on the keep vectors, before subsetting, so no
  # naughty matrix is ever built. Without drops the early check and the
  # validator cover everything.
  #
  # An all-zero table has both kinds of empties, so report both at once.
  emptied <- character(0)
  if (sum(keep_samples) == 0) {
    emptied <- c(
      emptied,
      "all samples are empty (all-zero) and would be dropped"
    )
  }
  if (sum(keep_features) == 0) {
    emptied <- c(
      emptied,
      "all features are empty (all-zero) and would be dropped"
    )
  }
  if (length(emptied) > 0) {
    stop_assertion(paste(emptied, collapse = "\n"), call = user_call)
  }
  if (sum(keep_features) < 2) {
    stop_assertion(
      paste0(
        "after dropping ",
        sum(!keep_features),
        " empty features only ",
        sum(keep_features),
        " remain, but at least two features are required"
      ),
      call = user_call
    )
  }

  # Construct and validate ---------------------------------------------------

  state <- new_state(
    data_type = "counts",
    log_base = NULL,
    winsorized = FALSE,
    user_replaced_zeros = FALSE,
    grouped_by = NULL,
    features_grouped_by_taxonomy_level = NULL
  ) |>
    audit_state()

  result <- new_dataset(
    counts = counts,
    sample_data = sample_data,
    taxonomy = taxonomy,
    sample_ids = sample_ids,
    feature_ids = feature_ids,
    state = state,
    provenance = new_provenance() |>
      append_step(
        step = "micropraxis",
        arguments = list(
          counts = counts,
          sample_data = sample_data,
          taxonomy = supplied_taxonomy,
          unassigned_taxonomy_labels = unassigned_taxonomy_labels,
          drop_empty_samples = drop_empty_samples,
          drop_empty_features = drop_empty_features
        ),
        call = user_call
      )
  )

  # Provenance above holds the original, pre-drop inputs; subset_dataset()
  # leaves provenance untouched.
  if (drop_anything) {
    result <- subset_dataset(
      result,
      keep_samples = keep_samples,
      keep_features = keep_features
    )
  }

  # Normally we call audit_blah at the end of pipelines, but since this one is
  # the "original" construction of the dataset, it is taking all user data,
  # so any errors (other than bugs) are ones that come from bad user data. And
  # so, we use the validate rather than the audit.
  result |> validate_dataset(call = user_call)
}
