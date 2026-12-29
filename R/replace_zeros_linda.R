# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Replace zeros using LinDA's imputation method
#'
#' Replaces zeros in the count matrix using the imputation strategy
#' described by LinDA (Zhou et al., 2022). For each zero at position
#' \[sample, feature\], the imputed value is the sample's library size
#' divided by the maximum library size across all samples in which that
#' feature is absent. Non-zero values are left unchanged.
#'
#' For a feature, the replacement value is scaled relative to the largest
#' library size among samples in which that feature is absent. This yields small
#' positive values that vary by library size.
#'
#' In this strategy, zeros are assumed to be left-censored missing data. That
#' is, the zero values are present because they fall below a specific
#' measurement threshold.
#'
#' The goal is to reduce false positives in LinDA when library size is
#' correlated with the covariate of interest. In the LinDA paper, the authors
#' show that pseudocount works well except in their scenario in which library
#' size differed between groups by 10-fold. However, it was found to be slightly
#' less powerful than pseudocount when library size was not correlated with the
#' covariate of interest.
#'
#' @param x A micropraxis dataset of untransformed counts that contains at
#'   least one zero.
#'
#' @return The input dataset with zeros replaced in the count
#'   matrix and a `"replace_zeros_linda"` step added to its
#'   provenance.
#'
#' @references Zhou, Huijuan, Kejun He, Jun Chen, and Xianyang Zhang. 2022.
#' "LinDA: Linear Models for Differential Abundance Analysis of Microbiome
#' Compositional Data." Genome Biology 23 (1): 95.
#'
#' @export
#'
replace_zeros_linda <- function(x) UseMethod("replace_zeros_linda")

#' @rdname replace_zeros_linda
#' @export
replace_zeros_linda.default <- function(x) {
  stop_dispatch(
    generic = "replace_zeros_linda",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname replace_zeros_linda
#' @export
replace_zeros_linda.micropraxis_dataset <- function(x) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)

  assert_data_type(x, allowed = "counts", call = user_call)
  assert_zeros_present(x, call = user_call)

  x$counts <- do_replace_zeros_linda(x$counts)

  x <- add_step(
    x,
    step = "replace_zeros_linda",
    arguments = list(),
    call = match.call()
  )

  # TRUE: go through the access functions
  state <- attr(x, "micropraxis_state", exact = TRUE)
  state$user_replaced_zeros <- TRUE
  attr(x, "micropraxis_state") <- state

  audit_dataset(x)

  x
}

do_replace_zeros_linda <- function(sample_by_feature_counts) {
  library_size <- rowSums(sample_by_feature_counts)
  nfeatures <- ncol(sample_by_feature_counts)
  zero_mask <- sample_by_feature_counts == 0

  # Library sizes broadcast to same shape as input
  library_size_matrix <- matrix(
    rep(library_size, times = nfeatures),
    ncol = nfeatures
  )

  # Library size at each position where the feature is absent, 0 elsewhere
  size_at_zeros <- library_size_matrix * zero_mask

  # Per-feature: max library size among samples where the feature is absent
  scaling_factor <- apply(size_at_zeros, 2, max, na.rm = TRUE)
  safe_scale <- ifelse(scaling_factor > 0, scaling_factor, 1)

  # Imputed value at each zero: library_size[sample] / scaling_factor[feature]
  imputed <- sweep(size_at_zeros, 2, safe_scale, "/")

  sample_by_feature_counts + imputed
}
