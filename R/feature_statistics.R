# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Describe the counts of each feature
#'
#' Reports, for each feature, its total reads, how many samples it is observed
#' in, and how sparse it is.
#'
#' `sparsity` is relative to the samples in `x` as it is when this function is
#' called, so filtering samples changes its denominator.
#'
#' @param x A dataset of counts.
#'
#' @return A data frame with one row per feature, in the order of `x`, with the
#'   feature IDs as row names and these columns:
#'   \describe{
#'     \item{`read_count`}{Total reads for the feature.}
#'     \item{`sample_count`}{Number of samples with a non-zero count for the
#'       feature.}
#'     \item{`sparsity`}{Fraction of samples with a zero count for the
#'       feature.}
#'   }
#'
#' @seealso [sample_statistics()] for the same table by sample.
#'
#' @examples
#' x <- do.call(micropraxis, moving_pictures)
#' feature_statistics(x) |> head()
#'
#' @export
#'
feature_statistics <- function(x) UseMethod("feature_statistics")

#' @rdname feature_statistics
#' @export
#'
feature_statistics.default <- function(x) {
  stop_dispatch(
    generic = "feature_statistics",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname feature_statistics
#' @export
#'
feature_statistics.micropraxis_dataset <- function(x) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)
  assert_data_type(x, allowed = "counts", call = user_call)

  do_feature_statistics(x$counts)
}

do_feature_statistics <- function(counts) {
  data.frame(
    read_count = unname(colSums(counts)),
    sample_count = unname(as.integer(colSums(counts > 0))),
    sparsity = unname(colSums(counts == 0) / nrow(counts)),
    row.names = colnames(counts)
  )
}
