# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Select samples
#'
#' @param x An object
#'
#' @param keep A character vector of sample IDs or numeric vector of sample
#' indices to retain. At least one sample must be selected.
#'
#' @param drop_empty Whether to drop features that have zero counts in all
#' remaining samples. If `FALSE`, an error is raised when removing samples
#' leaves any such features.
#'
#' @export
#'
select_samples <- function(x, keep, drop_empty = TRUE) {
  UseMethod("select_samples")
}

#' @rdname select_samples
#' @export
#'
select_samples.default <- function(x, keep, drop_empty = TRUE) {
  stop_dispatch(
    generic = "select_samples",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname select_samples
#' @export
#'
select_samples.micropraxis_dataset <- function(x, keep, drop_empty = TRUE) {
  validate_dataset(x)
  check_flag(drop_empty, "drop_empty", call = "select_samples")

  if (is.function(keep)) {
    stop_assertion(
      "'keep' must be a character or numeric vector, not a function. Maybe you meant filter_samples?"
    )
  }

  if (anyNA(keep)) {
    stop_assertion("'keep' must not contain NA values")
  }

  if (anyDuplicated(keep)) {
    warn_micropraxis("'keep' must not contain duplicate values")
  }

  if (length(keep) < 1) {
    stop_assertion("'keep' must contain at least one value")
  }

  all_ids <- sample_ids(x)

  if (length(keep) > length(all_ids)) {
    stop_assertion("'keep' must not contain more values than there are samples")
  }

  if (is.character(keep)) {
    bad_sample_ids <- setdiff(keep, all_ids)
    if (length(bad_sample_ids) > 0) {
      stop_assertion(
        "unknown sample IDs: ",
        paste(bad_sample_ids, collapse = ", ")
      )
    }

    where <- all_ids %in% keep
  } else if (is.numeric(keep)) {
    bad_indices <- keep[keep > length(all_ids)]
    if (length(bad_indices) > 0) {
      stop_assertion(
        "'keep' contains at least one index that is out of bounds: ",
        paste(bad_indices, collapse = ", ")
      )
    }

    # Defaults to FALSE
    where <- logical(length(all_ids))
    where[keep] <- TRUE
  } else {
    stop_assertion("'samples' must be a character or numeric vector")
  }

  x |>
    do_filter_samples(where, drop_empty) |>
    add_step(
      step = "select_samples",
      arguments = list(keep = keep, drop_empty = drop_empty),
      call = match.call()
    ) |>
    audit_dataset()
}
