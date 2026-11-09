# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `mpd` object constructor. Does no validation.
new_mpd <- function(
  counts,
  sample_data,
  taxonomy,
  sample_ids,
  feature_ids,
  state,
  provenance
) {
  structure(
    list(
      counts = counts,
      sample_data = sample_data,
      taxonomy = taxonomy,
      # Sample and Feature IDs are stored explicitly so that we can ensure no
      # operations mess them up, drop them unexpectedly, etc.
      sample_ids = sample_ids,
      feature_ids = feature_ids,
      state = state,
      provenance = provenance
    ),
    class = c("micropraxis_mpd", "micropraxis")
  )
}

#' Test whether an object is a micropraxis data object.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_mpd <- function(x) inherits(x, "micropraxis_mpd")

#' Test whether an object is a micropraxis object.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_micropraxis <- function(x) inherits(x, "micropraxis")

#' Print method for `micropraxis_mpd` objects.
#'
#' @param x A `micropraxis_mpd` object.
#' @param ... Additional arguments passed to `print()`.
#'
#' @rdname print
#' @export
#'
print.micropraxis_mpd <- function(x, ...) {
  cat(
    "A micropraxis_mpd object:\n",
    # Data message
    "     count data -- ",
    sample_count(x),
    " samples, ",
    feature_count(x),
    " features\n",
    # Sample data message
    "    sample data -- ",
    variable_count(x),
    " variables\n",
    # Taxonomy data message
    "  taxonomy data -- ",
    ifelse(is.null(taxonomy(x)), "none", "present"),
    "\n",
    sep = ""
  )
}

#' @rdname counts
#' @export
counts.micropraxis_mpd <- function(x) x$counts

#' @rdname sample_data
#' @export
sample_data.micropraxis_mpd <- function(x) x$sample_data

#' @rdname taxonomy
#' @export
taxonomy.micropraxis_mpd <- function(x) x$taxonomy


#' @rdname data_type
#' @export
data_type.micropraxis_mpd <- function(x) x$state$data_type

#' @rdname data_type
#' @export
`data_type<-.micropraxis_mpd` <- function(x, value) {
  x$state$data_type <- value
  x
}

#' @rdname provenance
#' @export
provenance.micropraxis_mpd <- function(x) x$provenance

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


# Shared invariant checks for mpd objects. stop_fn is called with a single
# message string; callers pass stop_assertion (user context) or stop_internal
# (post-transform audit context) to control which error class is thrown.
#
# The whole point of this indirection is to ensure that the user is presented
# with clear and actionable error messages. That is, we don't want the user to
# think they did something wrong if it is an internal error.
#
# TODO: we want to collect all errors and show them all to the user
check_mpd_fields <- function(x, stop_fn) {
  # TODO: need to check the taxonomy table

  if (!is_mpd(x)) {
    stop_fn("x must be a micropraxis_mpd object")
  }

  counts <- x$counts
  sample_data <- x$sample_data
  sample_ids <- x$sample_ids
  feature_ids <- x$feature_ids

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
    stop_assertion("counts must contain at least two features")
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

  check_state_fields(x$state, stop_fn = stop_fn)

  # All good! ----------------------------------------------------------------

  x
}

# Called from micropraxis() to validate user-supplied inputs.
# Throws assertion_error on failure.
#
# That is, the user has provided data that triggers one of these errors, so show
# them an assertion error.
validate_mpd <- function(x) {
  check_mpd_fields(x, stop_fn = stop_assertion)
}

# Called at the end of transform functions to verify the package produced a
# well-formed object. Throws internal_error on failure, indicating a bug.
#
# That is, we the package developers have made some mistake, or something else
# unexpected has happened, so show the users an internal error.
audit_mpd <- function(x) {
  check_mpd_fields(x, stop_fn = stop_internal)
}


#' Constructor for micropraxis `mpd` objects.
#'
#' Coerces and normalises inputs into a validated `mpd` object. `counts`
#' must have row names (sample IDs) and column names (feature IDs).
#' `sample_data`, if supplied, must have row names that match the row names
#' of `counts` exactly; rows are reordered silently with a warning when
#' necessary.
#'
#' @param counts A numeric matrix (samples x features) or a data frame
#'   that can be coerced to one. Row names are treated as sample IDs;
#'   column names as feature IDs.
#'
#' @param sample_data A data frame with one row per sample, or `NULL`. When
#'   `NULL` a minimal data frame containing only a `sample_id` column is
#'   created automatically.
#'
#' @param taxonomy A data frame with taxonomy info
#'
#' @return An object of class `c("mpd", "micropraxis")`.
#'
#' @export
#'
micropraxis <- function(counts, sample_data = NULL, taxonomy = NULL) {
  # Coerce counts ------------------------------------------------------------

  if (is.data.frame(counts)) {
    counts <- as.matrix(counts)
  }

  if (!is.matrix(counts)) {
    stop_assertion("counts must be a matrix")
  }

  if (ncol(counts) < 2) {
    stop_assertion("counts must contain at least two features")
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

  if (anyDuplicated(rownames(counts))) {
    stop_assertion("counts must have unique sample IDs (rownames)")
  }

  if (anyDuplicated(colnames(counts))) {
    stop_assertion("counts must have unique feature IDs (colnames)")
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
        "sample IDs specified in rownames of sample_data and counts must match"
      )
    }

    if (!identical(rownames(sample_data), sample_ids)) {
      message_micropraxis(
        "sample_data rows have been reordered to match counts"
      )
      sample_data <- sample_data[sample_ids, , drop = FALSE]
    }
  }

  # Synchronise rownames -----------------------------------------------------

  # This may be a bit paranoid at this point, but make doubly sure that the
  # rownames have survived in tact and are syncronized.
  rownames(counts) <- sample_ids
  rownames(sample_data) <- sample_ids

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

  result <- new_mpd(
    counts = counts,
    sample_data = sample_data,
    taxonomy = taxonomy,
    sample_ids = sample_ids,
    feature_ids = feature_ids,
    # TODO: we should probably check that the user has actually provided counts.
    # In theory, a user might try and provide log ratio transformed values, or
    # relative abundances, proportions, etc.
    state = state,
    provenance = new_provenance() |>
      append_step(
        step = "micropraxis",
        args = list(
          counts = counts,
          sample_data = sample_data,
          taxonomy = taxonomy
        ),
        call = match.call()
      )
  )

  # Normally we call audit_blah at the end of pipelines, but since this one is
  # the "original" construction of the mpd object, it is taking all user data,
  # so any errors (other than bugs) are ones that come from bad user data. And
  # so, we use the validate rather than the audit.
  result |> validate_mpd()
}
