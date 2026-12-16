// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#include "logger_r.h"
#include "micropraxis/data.h"
#include "micropraxis/error.h"
#include "micropraxis/fit_aitchison.h"
#include "micropraxis/proportionality.h"
#include "micropraxis/transforms.h"
#include "rng_normal_r.h"
#include "rng_uniform_r.h"
#include <RcppEigen.h>

// [[Rcpp::depends(RcppEigen)]]

// Only the replicate phis methods on the experimental-dirichlet branch call
// this; main keeps it so the shared C++ core doesn't have to be split.
// [[Rcpp::export]]
Rcpp::List glue_estimate_phis(
    const std::vector<Eigen::MatrixXd> &sample_x_feature_clr_replicates,
    const Eigen::VectorXd &cutoffs, const size_t permutation_count) {
  RngUniformR rng_uniform;

  try {
    auto result = micropraxis::proportionality::estimate_phis(
        sample_x_feature_clr_replicates, cutoffs, permutation_count,
        rng_uniform);

    return Rcpp::List::create(Rcpp::Named("values") = Rcpp::wrap(result.values),
                              Rcpp::Named("variances") =
                                  Rcpp::wrap(result.variances),
                              Rcpp::Named("false_discovery_rates") =
                                  Rcpp::wrap(result.false_discovery_rates));
  } catch (const micropraxis::Error &e) {
    // catches any other micropraxis error
    Rcpp::stop(e.what());
  } catch (const std::exception &e) {
    // catches Eigen errors, stdlib errors, etc.
    Rcpp::stop("Internal error: %s", e.what());
  }
}

// [[Rcpp::export]]
Rcpp::List
glue_estimate_phis_no_replicates(const Eigen::MatrixXd &sample_x_feature_clr,
                                 const Eigen::VectorXd &cutoffs,
                                 const size_t permutation_count) {
  RngUniformR rng_uniform;

  try {
    auto result = micropraxis::proportionality::estimate_phis_no_replicates(
        sample_x_feature_clr, cutoffs, permutation_count, rng_uniform);

    return Rcpp::List::create(Rcpp::Named("values") = Rcpp::wrap(result.values),
                              Rcpp::Named("false_discovery_rates") =
                                  Rcpp::wrap(result.false_discovery_rates));
  } catch (const micropraxis::Error &e) {
    // catches any other micropraxis error
    Rcpp::stop(e.what());
  } catch (const std::exception &e) {
    // catches Eigen errors, stdlib errors, etc.
    Rcpp::stop("Internal error: %s", e.what());
  }
}

// [[Rcpp::export]]
Rcpp::List glue_fit_aitchison(const Eigen::MatrixXd &counts,
                              const int base_taxa_index,
                              const Eigen::MatrixXd &covariates,
                              const int em_iterations, const int em_burn,
                              const double step_size, const int mc_iterations,
                              const int mc_burn,
                              const double zero_replacement_value) {

  RngNormalR rng_normal;
  RngUniformR rng_uniform;
  LoggerR logger;

  try {
    micropraxis::fit_aitchison::FitAitchisonResult result =
        micropraxis::fit_aitchison::fit_aitchison(
            // Should copy
            micropraxis::data::Counts(counts),
            static_cast<Eigen::Index>(base_taxa_index),
            // Should copy
            micropraxis::data::Covariates(covariates), em_iterations, em_burn,
            step_size, mc_iterations, mc_burn, zero_replacement_value,
            rng_normal, rng_uniform, logger);

    return Rcpp::List::create(
        Rcpp::Named("em_taxa_means") = Rcpp::wrap(result.logratios_taxa_means),
        Rcpp::Named("em_beta") = Rcpp::wrap(result.coefficients.data()),
        Rcpp::Named("em_fitted_y") = Rcpp::wrap(result.logratios.data()),
        Rcpp::Named("em_fitted_z") = Rcpp::wrap(result.proportions),
        Rcpp::Named("sigma_mean") = Rcpp::wrap(result.covariance.data()));

  } catch (const micropraxis::Error &e) {
    // catches any other micropraxis error
    Rcpp::stop(e.what());
  } catch (const std::exception &e) {
    // catches Eigen errors, stdlib errors, etc.
    Rcpp::stop("Internal error: %s", e.what());
  }
}

// [[Rcpp::export]]
Eigen::MatrixXd glue_to_composition_matrix(const Eigen::MatrixXd &logratios,
                                           const Eigen::Index base_taxa) {
  return micropraxis::transforms::to_composition_matrix(
      // Pretty sure this will copy because you can't move out of a const
      // reference
      micropraxis::data::AlrData(logratios), base_taxa);
}

// GCC and clang, the compilers R uses on every platform, define __OPTIMIZE__
// at -O1 and above. Builds without it are much slower (Eigen relies on
// inlining), and devtools::load_all() compiles at -O0 by default, so the R
// side warns when this is false.
// [[Rcpp::export]]
bool glue_compiled_with_optimization() {
#ifdef __OPTIMIZE__
  return true;
#else
  return false;
#endif
}
