# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Bayesian-multiplicative zero replacement
#'
#' Replaces count zeros with the geometric Bayesian-multiplicative (GBM) method
#' of zCompositions::cmultRepl. It picks the Dirichlet prior hyper-parameters
#' using the geometric mean for `s` and a leave-one-out estimate for `t`.
#'
#' @param x A micropraxis dataset.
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
  validate_dataset(x)

  assert_data_type(
    x,
    allowed = "counts",
    call = "replace_zeros_bayesian_multiplicative"
  )
  assert_zeros_present(x, call = "replace_zeros_bayesian_multiplicative")

  x$counts <- cmultRepl_gbm(x$counts)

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
}
