# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Describe the counts of each sample
#'
#' Reports, for each sample, its total reads, how many features it contains,
#' and how sparse it is.
#'
#' `sparsity` is relative to the features in `x` as it is when this function is
#' called, so filtering or grouping features changes its denominator.
#'
#' @param x A dataset of counts.
#'
#' @return A data frame with one row per sample, in the order of `x`, with the
#'   sample IDs as row names and these columns:
#'   \describe{
#'     \item{`read_count`}{Total reads in the sample.}
#'     \item{`feature_count`}{Number of features with a non-zero count in the
#'       sample.}
#'     \item{`sparsity`}{Fraction of features with a zero count in the sample.}
#'   }
#'
#' @seealso [feature_statistics()] for the same table by feature.
#'
#' @examples
#' x <- do.call(micropraxis, moving_pictures)
#' sample_statistics(x) |> head()
#'
#' @export
#'
sample_statistics <- function(x) UseMethod("sample_statistics")

#' @rdname sample_statistics
#' @export
#'
sample_statistics.default <- function(x) {
  stop_dispatch(
    generic = "sample_statistics",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname sample_statistics
#' @export
#'
sample_statistics.micropraxis_dataset <- function(x) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)
  assert_data_type(x, allowed = "counts", call = user_call)

  do_sample_statistics(x$counts)
}

# Takes a plain sample-by-feature count matrix, so it can also be applied to
# the rows of one group of samples.
do_sample_statistics <- function(counts) {
  data.frame(
    read_count = unname(rowSums(counts)),
    feature_count = unname(as.integer(rowSums(counts > 0))),
    sparsity = unname(rowSums(counts == 0) / ncol(counts)),
    row.names = rownames(counts)
  )
}
