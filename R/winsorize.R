# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors
#
# This code is based on the implementation presented MicrobiomeStat
# (https://github.com/cafferychen777/MicrobiomeStat), file R/linda.R, git
# commit: 7d68c1790b49661291e450ad5f73557b485b0f43 (2026-02-03), which is
# licensed under GPL-3, and the manuscript "LinDA: linear models for
# differential abundance analysis of microbiome compositional data" (Zhou et
# al., 2022) (doi: 10.1186/s13059-022-02655-5).
#
# Last upstream update based on: 11fb6e01f271c11bd8f6f1a97ad5a13908ab19a0
#                                (2026-06-06)

# These two functions are taken almost exactly from the `winsor.fun` function
# from the MicrobiomeStat package.

# Here, features are rows, and samples are columns.
winsorize_counts <- function(counts, winsorization_quantile) {
  Y <- counts
  # For count data: normalize, winsorize, then scale back
  N <- colSums(Y)
  P <- t(t(Y) / N)
  cut <- apply(P, 1, stats::quantile, winsorization_quantile)
  Cut <- matrix(rep(cut, ncol(Y)), nrow(Y))
  ind <- P > Cut
  P[ind] <- Cut[ind]
  Y <- round(t(t(P) * N))
  Y
}


# Here, features are rows, and samples are columns.
winsorize_proportions <- function(proportions, winsorization_quantile) {
  Y <- proportions
  # For proportion data: winsorize directly
  cut <- apply(Y, 1, stats::quantile, winsorization_quantile)
  Cut <- matrix(rep(cut, ncol(Y)), nrow(Y))
  ind <- Y > Cut
  Y[ind] <- Cut[ind]

  Y
}

#' Apply Winsorization to the data
#'
#' This procedure may introduce zeros into a count table that previously had
#' none. You may need to run a zero replacement method _after_ running this
#' function. (This is similar to how LinDA does it internally: Winsorize if the
#' user requests it, then handle zeros.)
#'
#' A feature that is nonzero in fewer than about `outlier_proportion` of the
#' samples has all of its counts clipped to zero. If that would happen to any
#' feature, or leave any sample with all zero counts, `winsorize()` stops with a
#' `micropraxis_data_error` (see [micropraxis_conditions]) rather than dropping
#' anything. Remove rare features first, for example with [filter_features()].
#'
#' Clipped values are rounded to whole numbers, as in LinDA, so the counts must
#' already be whole numbers; other counts are rejected.
#'
#' @param x A dataset with `data_type` `"counts"`, whose counts are whole
#'   numbers.
#'
#' @param outlier_proportion The expected proportion of outliers, a single
#' number at least 0 and less than 1. Values above the `1 - outlier_proportion`
#' quantile of
#' each feature will be winsorized. For reference, the default used in LinDA is
#' 0.03.
#'
#' @return The input dataset with outlier counts clipped and a
#'   `"winsorize"` step added to its provenance.
#'
#' @export
#'
winsorize <- function(x, outlier_proportion) UseMethod("winsorize")

#' @rdname winsorize
#' @export
winsorize.default <- function(x, outlier_proportion) {
  stop_dispatch(
    generic = "winsorize",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname winsorize
#' @export
winsorize.micropraxis_dataset <- function(x, outlier_proportion) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)

  assert_data_type(x, allowed = "counts", call = user_call)

  state <- attr(x, "micropraxis_state", exact = TRUE)

  refute_winsorized(state, call = user_call)

  refute_user_replaced_zeros(state, call = user_call)

  # winsorize_counts() follows LinDA's winsor.fun and rounds every value after
  # scaling back to counts. For whole-number counts that changes only the
  # clipped values; for other counts it would silently change every value, so
  # they are rejected instead of departing from upstream.
  if (any(x$counts != round(x$counts))) {
    stop_assertion(
      "counts must be whole numbers to be winsorized",
      call = user_call
    )
  }

  # 1 is excluded because the 0 quantile is each feature's minimum, so every
  # value would be clipped to it. Unchecked, TRUE would be taken as 1, and a
  # vector would be passed to quantile() as several probabilities and recycled
  # across the features.
  if (
    !is.numeric(outlier_proportion) ||
      length(outlier_proportion) != 1 ||
      !is.finite(outlier_proportion) ||
      outlier_proportion < 0 ||
      outlier_proportion >= 1
  ) {
    stop_assertion(
      "outlier_proportion must be a single number at least 0 and less than 1",
      call = user_call
    )
  }

  # Only counts are accepted above. If proportions are ever allowed, they need
  # winsorize_proportions(): winsorize_counts() rounds its result, which would
  # turn proportions into 0s and 1s.
  y <- winsorize_counts(
    # Internal count table for datasets is samples X features. So it must be
    # transposed.
    counts = t(x$counts),
    winsorization_quantile = 1 - outlier_proportion
  )

  assert_nothing_emptied(t(y), call = user_call)

  x$counts <- t(y)

  state$winsorized <- TRUE
  attr(x, "micropraxis_state") <- state

  x <- add_step(
    x,
    step = "winsorize",
    arguments = list(outlier_proportion = outlier_proportion),
    call = match.call()
  )

  audit_dataset(x)
}

# A feature that is nonzero in fewer than about outlier_proportion of samples
# has a cut quantile of 0, so every value is clipped to 0 and the feature is
# emptied. A sample whose only counts are in such features is emptied too.
# Either is a property of the user's data, not a package bug, so report it as a
# data error before audit_dataset() would report it as an internal one. Nothing
# is dropped automatically, as datasets never lose features or samples unless
# the user asks for it.
assert_nothing_emptied <- function(counts, call) {
  empty_features <- zero_count_features(counts)
  if (length(empty_features) > 0) {
    stop_data(
      paste0(
        "winsorizing would leave these features with all zero counts: ",
        paste(colnames(counts)[empty_features], collapse = ", "),
        "; remove rare features first, for example with filter_features()"
      ),
      call = call
    )
  }

  empty_samples <- zero_count_samples(counts)
  if (length(empty_samples) > 0) {
    stop_data(
      paste0(
        "winsorizing would leave these samples with all zero counts: ",
        paste(rownames(counts)[empty_samples], collapse = ", "),
        "; remove rare features or these samples first, for example with ",
        "filter_features() or filter_samples()"
      ),
      call = call
    )
  }
}
