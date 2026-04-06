# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

# Internal `mvd` object constructor. Does no validation.
new_mvd <- function(
  counts,
  metadata,
  sample_ids,
  feature_ids,
  state,
  provenance
) {
  structure(
    list(
      counts = counts,
      metadata = metadata,
      # Sample and Feature IDs are stored explicitly so that we can ensure no
      # operations mess them up, drop them unexpectedly, etc.
      sample_ids = sample_ids,
      feature_ids = feature_ids,
      state = state,
      provenance = provenance
    ),
    class = c("mvd", "microverse")
  )
}

# Shared invariant checks for mvd objects. stop_fn is called with a single
# message string; callers pass stop_assertion (user context) or stop_internal
# (post-transform audit context) to control which error class is thrown.
#
# The whole point of this indirection is to ensure that the user is presented
# with clear and actionable error messages. That is, we don't want the user to
# think they did something wrong if it is an internal error.
check_mvd_fields <- function(x, stop_fn) {
  counts <- x$counts
  metadata <- x$metadata
  sample_ids <- x$sample_ids
  feature_ids <- x$feature_ids

  # Type checks --------------------------------------------------------------

  if (!is.matrix(counts)) {
    stop_fn("counts must be a matrix")
  }

  if (!is.data.frame(metadata)) {
    stop_fn("metadata must be a data frame")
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

  if (ncol(metadata) < 1) {
    stop_fn("metadata must have at least one column")
  }

  # Cross-field consistency checks -------------------------------------------

  if (length(sample_ids) != nrow(counts)) {
    stop_fn("length of sample_ids must equal nrow(counts)")
  }

  if (length(sample_ids) != nrow(metadata)) {
    stop_fn("length of sample_ids must equal nrow(metadata)")
  }

  if (length(feature_ids) != ncol(counts)) {
    stop_fn("length of feature_ids must equal ncol(counts)")
  }

  if (!identical(rownames(counts), sample_ids)) {
    stop_fn("rownames(counts) must be identical to sample_ids")
  }

  if (!identical(rownames(metadata), sample_ids)) {
    stop_fn("rownames(metadata) must be identical to sample_ids")
  }

  if (!identical(colnames(counts), feature_ids)) {
    stop_fn("colnames(counts) must be identical to feature_ids")
  }

  x
}

# Called from mvd() to validate user-supplied inputs.
# Throws assertion_error on failure.
#
# That is, the user has provided data that triggers one of these errors, so show
# them an assertion error.
validate_mvd <- function(x) {
  check_mvd_fields(x, stop_fn = stop_assertion)
}

# Called at the end of transform functions to verify the package produced a
# well-formed object. Throws internal_error on failure, indicating a bug.
#
# That is, we the package developers have made some mistake, or something else
# unexpected has happened, so show the users an internal error.
audit_mvd <- function(x) {
  check_mvd_fields(x, stop_fn = stop_internal)
}


#' Constructor for `mvd` objects.
#'
#' Coerces and normalises inputs into a validated `mvd` object. `counts`
#' must have row names (sample IDs) and column names (feature IDs).
#' `metadata`, if supplied, must have row names that match the row names
#' of `counts` exactly; rows are reordered silently with a warning when
#' necessary.
#'
#' @param counts A numeric matrix (samples x features) or a data frame
#'   that can be coerced to one. Row names are treated as sample IDs;
#'   column names as feature IDs.
#' @param metadata A data frame with one row per sample, or `NULL`. When
#'   `NULL` a minimal data frame containing only a `sample_id` column is
#'   created automatically.
#'
#' @return An object of class `c("mvd", "microverse")`.
#'
#' @export
#'
mvd <- function(counts, metadata = NULL) {
  # Coerce counts ------------------------------------------------------------

  if (is.data.frame(counts)) {
    counts <- as.matrix(counts)
  }

  if (!is.numeric(counts)) {
    stop_assertion("counts must be numeric")
  }

  storage.mode(counts) <- "double"

  # Require names on counts --------------------------------------------------

  if (is.null(rownames(counts))) {
    stop_assertion("counts must have row names (sample IDs)")
  }

  if (is.null(colnames(counts))) {
    stop_assertion("counts must have column names (feature IDs)")
  }

  # Setup canonical IDs ------------------------------------------------------

  # These will be the "source of truth" to ensure names don't get dropped or
  # mangled.
  sample_ids <- rownames(counts)
  feature_ids <- colnames(counts)

  # Setup metadata -----------------------------------------------------------

  # If user doesn't provide metadata, we set up a basic metadata table.
  if (is.null(metadata)) {
    metadata <- data.frame(
      sample_id = sample_ids,
      row.names = sample_ids,
      stringsAsFactors = FALSE
    )
  } else {
    # Metadata tables are always stored as data.frames, even if they could be
    # stored as a matrix.
    if (is.matrix(metadata)) {
      metadata <- as.data.frame(metadata)
    }

    if (!setequal(rownames(metadata), sample_ids)) {
      stop_assertion(
        "sample IDs specified in rownames of metadata and counts must match"
      )
    }

    if (!identical(rownames(metadata), sample_ids)) {
      warning("metadata rows have been reordered to match counts")
      metadata <- metadata[sample_ids, , drop = FALSE]
    }
  }

  # Synchronise rownames -----------------------------------------------------

  # This may be a bit paranoid at this point, but make doubly sure that the
  # rownames have survived in tact and are syncronized.
  rownames(counts) <- sample_ids
  rownames(metadata) <- sample_ids

  # Construct and validate ---------------------------------------------------

  new_mvd(
    counts = counts,
    metadata = metadata,
    sample_ids = sample_ids,
    feature_ids = feature_ids,
    # TODO: we should probably check that the user has actually provided counts.
    # In theory, a user might try and provide log ratio transformed values, or
    # relative abundances, proportions, etc.
    state = list(
      data_type = "counts",
      # TODO: before, this was used to track if a zero replacement operation was
      # done. But that kind of messed up our state checking (as in calling CLR
      # on data with no zeros that had not been zero replaced was flagged as an
      # error when it shouldn't have been. Now, since this is purely a property
      # of the data, we could drop this field entirely from the state, and
      # provide a function to calculate it on demand.)
      zeros_absent = !any(counts == 0, na.rm = TRUE)
    ),
    provenance = list()
  ) |>
    validate_mvd()
}
