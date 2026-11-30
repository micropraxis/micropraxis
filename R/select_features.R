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
#'   indices to retain. At least two features must be selected. Indices must be
#'   whole numbers between 1 and the number of features; negative indices are
#'   not accepted (use [filter_features()] to drop features). Duplicate values
#'   are an error. The order of `keep` is ignored: the result keeps the
#'   features in their original order.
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
  validate_dataset(x, call = sys.call(-1L))
  check_flag(drop_empty, "drop_empty", call = "select_features")
  assert_data_type(x, allowed = "counts", call = "select_features")

  where <- selection_mask(
    keep,
    all_ids = feature_ids(x),
    kind = "feature",
    call = "select_features"
  )

  x |>
    do_filter_features(where, drop_empty) |>
    add_step(
      step = "select_features",
      arguments = list(keep = keep, drop_empty = drop_empty),
      call = match.call()
    ) |>
    audit_dataset()
}
