#' Internal `mvd` object constructor. Does no validation.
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

#' Validates that the data in the given list or structure conforms to the
#' expectations of a valid `mvd` object.
validate_mvd <- function(x) {
  counts <- x$counts
  metadata <- x$metadata
  sample_ids <- x$sample_ids
  feature_ids <- x$feature_ids

  # Type checks --------------------------------------------------------------

  if (!is.matrix(counts)) {
    stop("counts must be a matrix")
  }

  if (!is.data.frame(metadata)) {
    stop("metadata must be a data frame")
  }

  if (!is.character(sample_ids) || anyNA(sample_ids)) {
    stop("sample_ids must be a non-NA character vector")
  }

  if (!is.character(feature_ids) || anyNA(feature_ids)) {
    stop("feature_ids must be a non-NA character vector")
  }

  # Structure checks ---------------------------------------------------------

  if (nrow(counts) == 0 || ncol(counts) == 0) {
    stop("counts must be non-empty")
  }

  if (storage.mode(counts) != "double") {
    stop("counts must have storage mode double")
  }

  if (!all(is.finite(counts) | is.na(counts))) {
    stop("counts must contain only finite values or NA")
  }

  if (anyDuplicated(sample_ids) > 0) {
    stop("sample_ids must be unique")
  }

  if (anyDuplicated(feature_ids) > 0) {
    stop("feature_ids must be unique")
  }

  if (ncol(metadata) < 1) {
    stop("metadata must have at least one column")
  }

  # Cross-field consistency checks -------------------------------------------

  if (length(sample_ids) != nrow(counts)) {
    stop("length of sample_ids must equal nrow(counts)")
  }

  if (length(sample_ids) != nrow(metadata)) {
    stop("length of sample_ids must equal nrow(metadata)")
  }

  if (length(feature_ids) != ncol(counts)) {
    stop("length of feature_ids must equal ncol(counts)")
  }

  if (!identical(rownames(counts), sample_ids)) {
    stop("rownames(counts) must be identical to sample_ids")
  }

  if (!identical(rownames(metadata), sample_ids)) {
    stop("rownames(metadata) must be identical to sample_ids")
  }

  if (!identical(colnames(counts), feature_ids)) {
    stop("colnames(counts) must be identical to feature_ids")
  }

  x
}


#' Constructor for `mvd` objects.
#'
#' Coerces and normalises inputs into a validated `mvd` object. `counts`
#' must have row names (sample IDs) and column names (feature IDs).
#' `metadata`, if supplied, must have row names that match the row names
#' of `counts` exactly; rows are reordered silently with a warning when
#' necessary.
#'
#' @param counts A numeric matrix (features × samples) or a data frame
#'   that can be coerced to one. Row names are treated as sample IDs;
#'   column names as feature IDs.
#' @param metadata A data frame with one row per sample, or `NULL`. When
#'   `NULL` a minimal data frame containing only a `sample_id` column is
#'   created automatically.
#' @param state A list of semantic status flags for the data.
#' @param provenance A list recording transformations already applied.
#'
#' @return An object of class `c("mvd", "microverse")`.
#'
#' @export
#'
mvd <- function(counts, metadata = NULL, state = list(), provenance = list()) {
  # Coerce counts ------------------------------------------------------------

  if (is.data.frame(counts)) {
    counts <- as.matrix(counts)
  }

  # TODO: ensure that the counts are actually numeric. This will create NAs if
  # the data type is not really coercable to double.
  storage.mode(counts) <- "double"

  # Require names on counts --------------------------------------------------

  if (is.null(rownames(counts))) {
    stop("counts must have row names (sample IDs)")
  }

  if (is.null(colnames(counts))) {
    stop("counts must have column names (feature IDs)")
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

    if (is.null(rownames(metadata))) {
      stop("metadata must have row names (sample IDs)")
    }

    metadata_rownames <- rownames(metadata)

    if (!setequal(metadata_rownames, sample_ids)) {
      stop(
        "sample IDs specified in rownames of metadata and counts must match"
      )
    }

    # We want to keep things as clear as possible, so we ensure that the
    # ordering of sample IDs match between tables.
    if (!identical(metadata_rownames, sample_ids)) {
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
    state = state,
    provenance = provenance
  ) |>
    # This should be valid at this point, but we run the validator just to be
    # sure.
    validate_mvd()
}

add_step <- function(x, step, args = list()) {
  x$provenance <- append(
    x$provenance,
    list(list(step = step, args = args))
  )

  x
}

replace_zeros <- function(x, method, value) {
  # TODO: Check validaty of operation

  # TODO: Do the calculation

  # Update provenance
  x <- add_step(
    x,
    step = "replace_zeros",
    args = list(
      method = method,
      value = value
    )
  )

  # Return updated mvd object
  x
}

clr <- function(x) {
  # TODO: Check validaty of operation

  # TODO: Do the calculation

  # Update provenance
  x <- add_step(x, step = "clr")

  x
}
