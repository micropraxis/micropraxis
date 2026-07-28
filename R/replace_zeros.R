# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# TODO: do I really want to enforce zeros present, or rather that zeros have not
# yet been replaced?

#' Replace zeros with the pseudocount specified by `value`.
#'
#' @param x An `mpd` object.
#' @param value A numeric value with which any zeros in `counts` will be
#'   replaced.
#'
#' @export
#'
replace_zeros_pseudocount <- function(x, value) {
  validate_mpd(x)

  assert_data_type(x, allowed = "counts", call = "replace_zeros_pseudocount")
  assert_zeros_present(x, call = "replace_zeros_pseudocount")

  x$counts[x$counts == 0] <- value

  x <- add_step(
    x,
    step = "replace_zeros_pseudocount",
    args = list(value = value),
    call = match.call()
  )

  # TRUE: go through the access functions
  x$state$user_replaced_zeros <- TRUE

  audit_mpd(x)
}

#' Compositional multinomial zero replacement
#'
#' Uses "GBM" method from zCompositions::cmutlRepl. That is, it picks Dirichlet
#' prior hyper-paramters using geometric mean for `s` and a leave-one-out
#' estimate for `t`. Hence the "geometric" and "Bayesian" part of the name.
#'
#' @param x An `mpd` object.
#'
#' @references Martín-Fernández, Josep-Antoni, Karel Hron, Matthias Templ, Peter
#' Filzmoser, and Javier Palarea-Albaladejo. 2015. "Bayesian-Multiplicative
#' Treatment of Count Zeros in Compositional Data Sets." Statistical Modelling
#' 15 (2): 134–58.
#'
#' @references Palarea-Albaladejo, Javier, and Josep Antoni Martín-Fernández.
#' 2015. "zCompositions — R Package for Multivariate Imputation of Left-Censored
#' Data under a Compositional Approach." Chemometrics and Intelligent Laboratory
#' Systems 143 (April): 85–96.
#'
#' @export
#'
replace_zeros_cmult_gbm <- function(x) {
  validate_mpd(x)

  assert_data_type(x, allowed = "counts", call = "replace_zeros_pseudocount")
  assert_zeros_present(x, call = "replace_zeros_pseudocount")

  x$counts <- cmultRepl_gbm(x$counts)

  x <- add_step(
    x,
    step = "replace_zeros_cmult_gbm",
    args = list(),
    call = match.call()
  )

  # TRUE: go through the access functions
  x$state$user_replaced_zeros <- TRUE

  audit_mpd(x)
}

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
#' show that pseudocount works well except in their scenario in which libray
#' size differed between groups by 10-fold. However, it was found to be slightly
#' less powerful than pseudocount when library size was not correlated with the
#' covariate of interest.
#'
#' @param x An `mpd` object with data type `"counts"` that contains at
#'   least one zero.
#'
#' @return The input `mpd` object with zeros replaced in the count
#'   matrix and a `"replace_zeros_linda"` step appended to the audit
#'   log.
#'
#' @references Zhou, Huijuan, Kejun He, Jun Chen, and Xianyang Zhang. 2022.
#' "LinDA: Linear Models for Differential Abundance Analysis of Microbiome
#' Compositional Data." Genome Biology 23 (1): 95.

#'
#' @export
#'
replace_zeros_linda <- function(x) {
  validate_mpd(x)

  assert_data_type(x, allowed = "counts", call = "replace_zeros_pseudocount")
  assert_zeros_present(x, call = "replace_zeros_pseudocount")

  x$counts <- do_replace_zeros_linda(x$counts)

  x <- add_step(
    x,
    step = "replace_zeros_linda",
    args = list(),
    call = match.call()
  )

  # TRUE: go through the access functions
  x$state$user_replaced_zeros <- TRUE

  audit_mpd(x)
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
