// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#pragma once
#include "micropraxis/error.h"
#include "micropraxis/rng_uniform.h"
#include <Eigen/Dense>
#include <algorithm> // std::min
#include <cassert>
#include <iostream>
#include <limits>
#include <vector>

namespace micropraxis {
namespace proportionality {
namespace detail {

// Internal marker for phi values with an undefined or unbounded denominator.
// It is replaced at the estimator boundary and never returned to R.
constexpr double k_max_phi = 1e300;

using BoolArray = Eigen::Array<bool, Eigen::Dynamic, Eigen::Dynamic>;

// The relative denominator floor bounds every legitimate phi far below the
// sentinel, so this exact threshold distinguishes only degenerate pairs.
inline BoolArray degenerate_mask(const Eigen::MatrixXd &phis) {
  return phis.array() >= k_max_phi;
}

inline void replace_degenerate_with_inf(Eigen::MatrixXd &phis,
                                        const BoolArray &mask) {
  constexpr double k_inf = std::numeric_limits<double>::infinity();
  phis = mask.select(k_inf, phis.array()).matrix();
}

// NOTE: there is a similar function in fit_aitchison to do running mean
// updates. Should combine them.

/**
 * Updates a running mean and M2 (sum of squared deviations) in-place using
 * Welford's online algorithm:
 *
 *   delta   = x_n - mean_{n-1}
 *   mean_n  = mean_{n-1} + delta / n
 *   delta2  = x_n - mean_n
 *   M2_n    = M2_{n-1} + delta * delta2   (element-wise)
 *
 * To recover variance after accumulation:
 *   sample variance     = M2 / (n - 1)
 *   population variance = M2 / n
 *
 * @param mean
 *     Running mean, updated in-place.
 * @param M2
 *     Running sum of squared deviations, updated in-place.
 *     Must be zero-initialized before the first call.
 * @param x_n
 *     The new item to incorporate.
 * @param prior_count
 *     Number of items already incorporated (same semantics as update_mean).
 */

inline void update_mean_and_M2(Eigen::MatrixXd &mean, Eigen::MatrixXd &M2,
                               const Eigen::MatrixXd &x_n,
                               const long prior_count) {
  assert(mean.rows() == x_n.rows());
  assert(mean.cols() == x_n.cols());
  assert(M2.rows() == x_n.rows());
  assert(M2.cols() == x_n.cols());

  const double n = static_cast<double>(prior_count + 1);

  Eigen::ArrayXXd delta = x_n.array() - mean.array();
  mean.array() += delta / n;
  Eigen::ArrayXXd delta2 = x_n.array() - mean.array();
  M2.array() += delta * delta2;
}

template <typename Vector, typename RngUniform>
inline void fisher_yates_shuffle(Vector &&values, const RngUniform &rng) {
  for (Eigen::Index i = values.size() - 1; i > 0; --i) {
    const Eigen::Index j =
        static_cast<Eigen::Index>(rng(0.0, static_cast<double>(i + 1)));
    std::swap(values.derived().coeffRef(i), values.derived().coeffRef(j));
  }
}

template <typename RngUniform>
inline void shuffle_each_row_in_place(Eigen::MatrixXd &x,
                                      const RngUniform &rng) {
  for (Eigen::Index i = 0; i < x.rows(); ++i) {
    fisher_yates_shuffle(x.row(i), rng);
  }
}

template <typename RngUniform>
inline void shuffle_each_column_in_place(Eigen::MatrixXd &x,
                                         const RngUniform &rng) {
  for (Eigen::Index j = 0; j < x.cols(); ++j) {
    fisher_yates_shuffle(x.col(j), rng);
  }
}

inline Eigen::VectorXd
count_upper_triangle_values_less_than_cutoffs(const Eigen::VectorXd &cutoffs,
                                              const Eigen::MatrixXd &values) {
  Eigen::VectorXd result = Eigen::VectorXd::Zero(cutoffs.size());

  // TODO: assert cutoffs are sorted

  // Iterate through upper triangle
  for (auto j = 1; j < values.cols(); ++j) {
    for (auto i = 0; i < j; ++i) {

      const auto value = values(i, j);

      // Iterate through the cutoffs. Save some comparisons by going top to
      // bottom. There's a lot more "mass" in the top end, so this cuts off
      // about half the calculations.
      for (auto cutoff_index = cutoffs.size() - 1; cutoff_index >= 0;
           --cutoff_index) {
        auto cutoff = cutoffs[cutoff_index];

        // Use !(value < cutoff) rather than value >= cutoff so a NaN value
        // (for example, an undefined phi; see phis_matrix) breaks out of
        // the loop instead of being counted as a discovery at every
        // threshold.
        if (!(value < cutoff)) {
          break;
        }

        result[cutoff_index] += 1.0;
      }
    }
  }

  return result;
}

inline Eigen::Index upper_triangle_size(const Eigen::Index n) {
  return n * (n - 1) / 2;
}

} // namespace detail

// A simple loop version of phis does p * (p-1) / 2 independent variance
// computations (each dealing with n elements). This one does one (p, n) x (n,
// p) matrix multiplication, followed by (p, p) elementwise arithmetic. Matrix
// multiplication will dominate the runtime, but Eigen _should_ use BLAS for
// that.
// Degenerate pairs are returned as detail::k_max_phi. Callers outside the
// estimators must handle this internal marker.
inline Eigen::MatrixXd
phis_matrix(const Eigen::MatrixXd &sample_by_feature_clr) {
  // TODO: rename to nsamples, nfeatures
  const Eigen::Index n = sample_by_feature_clr.rows();
  const Eigen::Index p = sample_by_feature_clr.cols();

  // Center columns (should already be zero-mean for CLR, but be safe)
  Eigen::MatrixXd X =
      // Subtract the next row vector from every row of this matrix
      sample_by_feature_clr.rowwise() -
      // Produce a row vector (1, p), one mean per feature column
      sample_by_feature_clr.colwise().mean();
  assert(X.rows() == n);
  assert(X.cols() == p);

  // Full (p, p) covariance matrix. Eigen _should_ do this as one BLAS dgemm
  // call...
  //
  // C(i, j): cov(feature_i, feature_j), that is covariance between features i
  // and j across all n samples.
  //
  // C(i, i): the diagonal is cov(feature_i, feature_i) == var(feature_i)
  //
  // (X.transpose() * X): sum of outer products
  Eigen::MatrixXd C = (X.transpose() * X) / (n - 1);

  // Recall:
  //
  // var(x - y) = var(x) + var(y) - 2 * cov(x, y)
  // var(x + y) = var(x) + var(y) + 2 * cov(x, y)
  //
  // phi(x, y) = var(x - y) / var(x + y)
  //           = (var(x) + var(y) - 2 * cov(x, y)) /
  //             (var(x) + var(y) + 2 * cov(x, y))
  //
  // All those values are in `C`.

  // This is a column vector representing the variance of each feature
  //
  // variances(i) = var(feature_i)
  Eigen::VectorXd variances = C.diagonal();
  assert(variances.size() == p);

  // (p, p) matrix of pairwise variance sums
  //
  // var_sum(i, j) = var(i) + var(j)
  Eigen::MatrixXd var_sum =
      // This tiles/broadcats variances colvec p times horizontally to give a
      // matrix where every column is the same variance vector dim = (p, p).
      //
      // M(i, j) = var(feature_i) for all j
      variances.replicate(1, p) +
      // Transpose variances to row vector, then broadcast p times vertically,
      // dim = (p,p). Each row is the same variance vector.
      //
      // M(i, j) = var(feature_j) for all i
      variances.transpose().replicate(p, 1);

  // var(x - y) can be pushed slightly negative by floating-point
  // cancellation; clamp it at 0 since a variance cannot be negative.
  //
  // var(x + y) is the more serious case: for (near-)anti-correlated CLR
  // features it is genuinely close to zero, so cancellation in
  // var_sum + 2 * C can leave it negative. That would silently turn an
  // anti-correlated pair into a large negative phi, making it look like a
  // strong proportionality signal. Detect a near-zero denominator with a
  // tolerance scaled by var_sum. Cancellation error scales with the operands,
  // not with a fixed absolute value, so a fixed epsilon is inappropriate.
  // Report these pairs as maximally non-proportional instead of dividing.
  //
  // TODO: phi (and phi_s) should never be negative anyway, so we should
  // probably have some check for it somewhere
  //
  // A large finite sentinel is used rather than positive infinity so
  // downstream consumers, in particular update_mean_and_M2's Welford
  // accumulation, do not hit Inf - Inf = NaN. Estimators replace this marker
  // before returning their results.
  constexpr double k_relative_denom_tolerance = 1e-12;

  Eigen::ArrayXXd numerator = (var_sum - 2.0 * C).array().max(0.0);
  Eigen::ArrayXXd denominator = (var_sum + 2.0 * C).array();
  Eigen::ArrayXXd denom_floor =
      k_relative_denom_tolerance * var_sum.array().max(0.0);

  Eigen::MatrixXd phi = (denominator <= denom_floor)
                            .select(detail::k_max_phi, numerator / denominator);

  // Explicitly zero the diagonal.  Should be zero, but floating point
  // arithmetic might leave some tiny error from subtraction.
  phi.diagonal().setZero();

  // Done!
  return phi;
}

struct ProportionalityReplicateResult {
  Eigen::MatrixXd values;
  Eigen::VectorXd false_discoveries_across_permutations;
};

template <typename RngUniform>
ProportionalityReplicateResult estimate_phis_for_replicate(
    const Eigen::MatrixXd &sample_x_feature_clr, const Eigen::VectorXd &cutoffs,
    const size_t permutation_count, const RngUniform &rng) {

  // Copy the matrix
  Eigen::MatrixXd shuffled = sample_x_feature_clr;

  Eigen::VectorXd false_discoveries = Eigen::VectorXd::Zero(cutoffs.size());

  for (size_t i = 0; i < permutation_count; ++i) {
    detail::shuffle_each_row_in_place(shuffled, rng);

    false_discoveries += detail::count_upper_triangle_values_less_than_cutoffs(
        cutoffs, phis_matrix(shuffled));
  }

  const Eigen::MatrixXd signal_phis = phis_matrix(sample_x_feature_clr);

  return ProportionalityReplicateResult{signal_phis, false_discoveries};
}

struct ProportionalityEstimate {
  Eigen::MatrixXd values;
  Eigen::MatrixXd variances;
  Eigen::VectorXd false_discovery_rates;
};

template <typename RngUniform>
ProportionalityEstimate estimate_phis(
    const std::vector<Eigen::MatrixXd> &sample_x_feature_clr_replicates,
    const Eigen::VectorXd &cutoffs, const size_t permutation_count,
    const RngUniform &rng) {

  Eigen::VectorXd total_false_discoveries =
      Eigen::VectorXd::Zero(cutoffs.size());

  assert(sample_x_feature_clr_replicates.size() > 1);

  // Do the first one separately so we can get starting values for the mean
  // and variance.
  auto result = estimate_phis_for_replicate(sample_x_feature_clr_replicates[0],
                                            cutoffs, permutation_count, rng);
  Eigen::MatrixXd mean_phis = result.values;
  detail::BoolArray degenerate = detail::degenerate_mask(result.values);
  Eigen::MatrixXd M2_phis =
      Eigen::MatrixXd::Zero(mean_phis.rows(), mean_phis.cols());

  // Replicate 0's permutations were already run above; count their false
  // discoveries too. Otherwise null_size, which is sized for all
  // replicate_count replicates, overstates the denominator and biases the FDR
  // down by a factor of (replicate_count - 1) / replicate_count.
  total_false_discoveries += result.false_discoveries_across_permutations;

  // Estimate the phi and FD count for each of the replicates
  size_t replicate_count = sample_x_feature_clr_replicates.size();
  for (size_t i = 1; i < replicate_count; ++i) {
    auto result = estimate_phis_for_replicate(
        sample_x_feature_clr_replicates[i], cutoffs, permutation_count, rng);

    total_false_discoveries += result.false_discoveries_across_permutations;

    degenerate = degenerate || detail::degenerate_mask(result.values);
    detail::update_mean_and_M2(mean_phis, M2_phis, result.values, i);
  }

  // Welford accumulation uses the finite sentinel; replace it only after all
  // replicates have been incorporated so undefined pairs do not overflow M2.
  detail::replace_degenerate_with_inf(mean_phis, degenerate);

  // Count discoveries
  Eigen::VectorXd discoveries =
      detail::count_upper_triangle_values_less_than_cutoffs(cutoffs, mean_phis);
  // Convert any zero entries to 1 so the division doesn't blow up.
  discoveries = discoveries.array().max(1.0);

  // Count false discoveries
  const Eigen::Index unique_pair_count =
      detail::upper_triangle_size(mean_phis.cols());
  Eigen::Index null_size =
      unique_pair_count * replicate_count * permutation_count;
  Eigen::VectorXd false_discovery_proportion =
      total_false_discoveries / static_cast<double>(null_size);
  Eigen::VectorXd expected_false_discoveries =
      false_discovery_proportion * unique_pair_count;
  Eigen::VectorXd false_discovery_rates =
      expected_false_discoveries.array() / discoveries.array();

  // M2_phis accumulates one term per replicate (via update_mean_and_M2), not
  // per permutation, so the unbiased sample variance divides by
  // (replicate_count - 1).
  //
  // NOTE: an old bugged version had this as permutation_count - 1
  Eigen::MatrixXd variances =
      M2_phis / static_cast<double>(replicate_count - 1);
  variances =
      degenerate
          .select(std::numeric_limits<double>::quiet_NaN(), variances.array())
          .matrix();

  return ProportionalityEstimate{mean_phis, variances, false_discovery_rates};
}

struct ProportionalityEstimateNoReplicates {
  Eigen::MatrixXd values;
  Eigen::VectorXd false_discovery_rates;
};

/// Similar to estimate_phis_for_replicate, except that we actually go ahead and
/// calcuate the FDR table too.
template <typename RngUniform>
ProportionalityEstimateNoReplicates estimate_phis_no_replicates(
    const Eigen::MatrixXd &sample_x_feature_clr, const Eigen::VectorXd &cutoffs,
    const size_t permutation_count, const RngUniform &rng) {

  // Copy the matrix
  Eigen::MatrixXd shuffled = sample_x_feature_clr;

  Eigen::VectorXd false_discoveries = Eigen::VectorXd::Zero(cutoffs.size());

  for (size_t i = 0; i < permutation_count; ++i) {
    detail::shuffle_each_row_in_place(shuffled, rng);

    false_discoveries += detail::count_upper_triangle_values_less_than_cutoffs(
        cutoffs, phis_matrix(shuffled));
  }

  Eigen::MatrixXd signal_phis = phis_matrix(sample_x_feature_clr);
  detail::replace_degenerate_with_inf(signal_phis,
                                      detail::degenerate_mask(signal_phis));

  // Count discoveries
  Eigen::VectorXd discoveries =
      detail::count_upper_triangle_values_less_than_cutoffs(cutoffs,
                                                            signal_phis);
  // Convert any zero entries to 1 so the division doesn't blow up.
  discoveries = discoveries.array().max(1.0);

  // Count false discoveries
  const Eigen::Index unique_pair_count =
      detail::upper_triangle_size(signal_phis.cols());
  Eigen::Index null_size = unique_pair_count * permutation_count;
  Eigen::VectorXd false_discovery_proportion =
      false_discoveries / static_cast<double>(null_size);
  Eigen::VectorXd expected_false_discoveries =
      false_discovery_proportion * unique_pair_count;
  Eigen::VectorXd false_discovery_rates =
      expected_false_discoveries.array() / discoveries.array();

  return ProportionalityEstimateNoReplicates{signal_phis,
                                             false_discovery_rates};
}

} // namespace proportionality
} // namespace micropraxis
