# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Select features
#'
#' Features can only be selected while the data are counts, so select before
#' [clr()]. Each CLR value depends on every feature in its sample, so after
#' dropping features the remaining values would no longer be the CLR of the
#' features that remain.
#'
#' @param x A dataset with `data_type` `"counts"`.
#'
#' @param keep A character vector of feature IDs or numeric vector of feature
#'   indices to retain. At least two features must be selected.
#'
#' @param drop_empty Whether to drop empty features.
#'
#' @export
#'
select_features <- function(x, keep, drop_empty = TRUE) {
  UseMethod("select_features")
}

#' @rdname select_features
#' @export
#'
select_features.default <- function(x, keep, drop_empty = TRUE) {
  stop_dispatch(
    generic = "select_features",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname select_features
#' @export
#'
select_features.micropraxis_dataset <- function(x, keep, drop_empty = TRUE) {
  validate_dataset(x)
  check_flag(drop_empty, "drop_empty", call = "select_features")
  assert_data_type(x, allowed = "counts", call = "select_features")

  if (is.function(keep)) {
    stop_assertion(
      "'keep' must be a character or numeric vector, not a function. Maybe you meant filter_features?"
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

  all_ids <- feature_ids(x)

  # TODO: negative?

  if (is.character(keep)) {
    bad_feature_ids <- setdiff(keep, all_ids)
    if (length(bad_feature_ids) > 0) {
      stop_assertion(
        "unknown feature IDs: ",
        paste(bad_feature_ids, collapse = ", ")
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
    stop_assertion("'features' must be a character or numeric vector")
  }

  x |>
    do_filter_features(where, drop_empty) |>
    add_step(
      step = "select_features",
      arguments = list(keep = keep, drop_empty = drop_empty),
      call = match.call()
    ) |>
    audit_dataset()
}
