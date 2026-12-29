# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Bayesian-multiplicative zero replacement
#'
#' Replaces count zeros with the geometric Bayesian-multiplicative (GBM) method
#' of zCompositions::cmultRepl. It picks the Dirichlet prior hyper-parameters
#' using the geometric mean for `s` and a leave-one-out estimate for `t`.
#'
#' @param x A micropraxis dataset of untransformed counts that contains at
#'   least one zero. Every feature must have positive counts in at least two
#'   samples; see Details.
#'
#' @details
#' The prior for each sample is estimated from the counts of the other samples
#' (the leave-one-out estimate of `t`). A feature with positive counts in only
#' one sample has no counts in the other samples, so its prior is zero for that
#' sample and the method is undefined. An error naming such features is raised
#' before any replacement; remove them first, for example with
#' [filter_features()].
#'
#' As in zCompositions, an imputed value that would make a zero look more
#' abundant than the smallest observed proportion of its feature is lowered to
#' 65% of that smallest proportion.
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
#' @return The input dataset with zeros replaced in `counts` and a
#'   `"replace_zeros_bayesian_multiplicative"` step added to its provenance.
#'
#' @export
#'
replace_zeros_bayesian_multiplicative <- function(x) {
  UseMethod("replace_zeros_bayesian_multiplicative")
}

#' @rdname replace_zeros_bayesian_multiplicative
#' @export
replace_zeros_bayesian_multiplicative.default <- function(x) {
  stop_dispatch(
    generic = "replace_zeros_bayesian_multiplicative",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname replace_zeros_bayesian_multiplicative
#' @export
replace_zeros_bayesian_multiplicative.micropraxis_dataset <- function(x) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)

  assert_data_type(x, allowed = "counts", call = user_call)
  assert_zeros_present(x, call = user_call)
  assert_features_in_two_samples(x$counts, call = user_call)

  x$counts <- cmultRepl_gbm(x$counts, call = user_call)

  x <- add_step(
    x,
    step = "replace_zeros_bayesian_multiplicative",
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

# The leave-one-out estimate of `t` for a sample sums each feature over the
# other samples, so a feature positive in only one sample gets t = 0 there, and
# cmultRepl() stops with a message in zCompositions' terms. Checking up front
# names the features and keeps the requirement on the documented contract.
#
# Note that this should also ensure that this BM ZR method never returns count
# tables that still have zeros.
assert_features_in_two_samples <- function(sample_by_feature_counts, call) {
  positive_sample_counts <- colSums(sample_by_feature_counts > 0)
  too_few <- names(positive_sample_counts)[positive_sample_counts < 2]

  if (length(too_few) > 0) {
    shown <- 10
    stop_argument(
      paste0(
        "every feature must have positive counts in at least two samples, ",
        "but these do not: ",
        paste(utils::head(too_few, shown), collapse = ", "),
        if (length(too_few) > shown) {
          paste0(", and ", length(too_few) - shown, " more")
        },
        ". Remove them first, for example with filter_features()"
      ),
      call = call
    )
  }

  invisible(sample_by_feature_counts)
}
