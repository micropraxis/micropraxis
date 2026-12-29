# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Select samples
#'
#' Samples can only be selected while the data are counts, so select before
#' [clr()]. `drop_empty_features` treats a feature that is zero in every
#' remaining sample as absent, but in CLR data such a feature sits at the
#' geometric mean of every sample and is not absent at all.
#'
#' @param x A dataset of untransformed counts.
#'
#' @param keep A character vector of sample IDs or numeric vector of sample
#' indices to retain. At least one sample must be selected. Indices must be
#' whole numbers between 1 and the number of samples; negative indices are not
#' accepted (use [filter_samples()] to drop samples). Duplicate values are an
#' error. The order of `keep` is ignored: the result keeps the samples in their
#' original order.
#'
#' @param drop_empty_features Whether to drop features that have zero counts in
#' all remaining samples. If `FALSE`, an error is raised when removing samples
#' leaves any such features. The default is `TRUE`, unlike the `drop_empty_*`
#' arguments of [micropraxis()]: here the features are left empty by the
#' selection you asked for, so dropping them follows from it.
#'
#' @return The filtered dataset, with its sample data and taxonomy subset to
#'   match and a `"select_samples"` step added to its provenance.
#'
#' @export
#'
select_samples <- function(x, keep, drop_empty_features = TRUE) {
  UseMethod("select_samples")
}

#' @rdname select_samples
#' @export
#'
select_samples.default <- function(x, keep, drop_empty_features = TRUE) {
  stop_dispatch(
    generic = "select_samples",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname select_samples
#' @export
#'
select_samples.micropraxis_dataset <- function(
  x,
  keep,
  drop_empty_features = TRUE
) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)
  check_flag(drop_empty_features, "drop_empty_features", call = user_call)
  assert_data_type(x, allowed = "counts", call = user_call)

  where <- selection_mask(
    keep,
    all_ids = sample_ids(x),
    kind = "sample",
    call = user_call
  )

  selected <- x |>
    do_filter_samples(where, drop_empty_features, call = user_call) |>
    add_step(
      step = "select_samples",
      arguments = list(keep = keep, drop_empty_features = drop_empty_features),
      call = match.call()
    )

  audit_dataset(selected)

  selected
}
