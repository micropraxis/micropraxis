// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#include "test_helpers.h"
#include <Eigen/Dense>
#include <algorithm>
#include <catch2/catch_test_macros.hpp>
#include <cmath>
#include <cstdint>
#include <limits>
#include <micropraxis/proportionality.h>
#include <random>
#include <vector>

namespace {

// Deterministic RNG matching the rng(lo, hi) -> double interface that the
// shuffles use. State is mutable so it can be passed as `const RngUniform &`.
struct SeededUniform {
  mutable std::mt19937_64 gen;
  explicit SeededUniform(std::uint64_t seed) : gen(seed) {}
  double operator()(double lo, double hi) const {
    const double v = std::uniform_real_distribution<double>(lo, hi)(gen);
    return std::min(v, std::nextafter(hi, lo)); // never return hi itself
  }
};

// Random sample by feature matrix with each row centred (so rows sum to zero,
// like CLR output).
Eigen::MatrixXd random_clr_like(Eigen::Index n, Eigen::Index p,
                                std::uint64_t seed) {
  std::mt19937_64 gen(seed);
  std::normal_distribution<double> dist(0.0, 1.0);
  Eigen::MatrixXd X(n, p);
  for (Eigen::Index j = 0; j < p; ++j)
    for (Eigen::Index i = 0; i < n; ++i)
      X(i, j) = dist(gen);
  X.colwise() -= X.rowwise().mean();
  return X;
}

// phi = var(x - y) / var(x + y) is mathematically in [0, +inf]. Whatever the
// library decides to do for degenerate pairs (Inf, NA, cap), it must never
// return NaN or a negative value.
void require_phi_not_nan_or_negative(const Eigen::MatrixXd &phi, Eigen::Index i,
                                     Eigen::Index j) {
  INFO("phi(" << i << ", " << j << ") = " << phi(i, j));
  REQUIRE_FALSE(std::isnan(phi(i, j)));
  REQUIRE(phi(i, j) >= 0.0);
}

void require_no_finite_sentinel(const Eigen::MatrixXd &values) {
  constexpr double k_max_phi = micropraxis::proportionality::detail::k_max_phi;
  for (Eigen::Index j = 0; j < values.cols(); ++j) {
    for (Eigen::Index i = 0; i < values.rows(); ++i) {
      INFO("values(" << i << ", " << j << ") = " << values(i, j));
      REQUIRE((values(i, j) == std::numeric_limits<double>::infinity() ||
               values(i, j) < k_max_phi));
    }
  }
}

} // namespace

TEST_CASE("count_upper_triangle_values_less_than_cutoffs counts every pair") {
  using micropraxis::proportionality::detail::
      count_upper_triangle_values_less_than_cutoffs;
  using micropraxis::proportionality::detail::upper_triangle_size;

  SECTION("includes the pairs next to the diagonal, (j-1, j)") {
    // Distinct upper-triangle values; diagonal and lower triangle are 0.0 so
    // that reading them would visibly change the counts.
    Eigen::MatrixXd v = Eigen::MatrixXd::Zero(4, 4);
    v(0, 1) = 0.05;
    v(0, 2) = 0.3;
    v(0, 3) = 0.7;
    v(1, 2) = 0.2;
    v(1, 3) = 0.6;
    v(2, 3) = 0.9;

    Eigen::VectorXd cutoffs(3);
    cutoffs << 0.1, 0.5, 1.0;

    // strictly less than: <0.1 -> {0.05}; <0.5 -> {0.05, 0.3, 0.2}; <1.0 -> all
    Eigen::VectorXd expected(3);
    expected << 1.0, 3.0, 6.0;

    requireApproxEqual(
        count_upper_triangle_values_less_than_cutoffs(cutoffs, v), expected,
        0.0);
  }

  SECTION("counts p * (p - 1) / 2 pairs for p = 2..8") {
    Eigen::VectorXd cutoffs(1);
    cutoffs << 1.0;

    for (Eigen::Index p = 2; p <= 8; ++p) {
      CAPTURE(p);
      // Upper triangle below the cutoff; everything else above it.
      Eigen::MatrixXd v = Eigen::MatrixXd::Constant(p, p, 100.0);
      for (Eigen::Index j = 1; j < p; ++j)
        for (Eigen::Index i = 0; i < j; ++i)
          v(i, j) = 0.5;

      const Eigen::VectorXd counts =
          count_upper_triangle_values_less_than_cutoffs(cutoffs, v);
      REQUIRE(counts[0] == static_cast<double>(upper_triangle_size(p)));
    }
  }

  SECTION("NaN is never counted as being below a cutoff") {
    Eigen::MatrixXd v = Eigen::MatrixXd::Constant(3, 3, 2.0);
    v(0, 2) =
        std::numeric_limits<double>::quiet_NaN(); // a pair the loop visits

    Eigen::VectorXd cutoffs(2);
    cutoffs << 0.5, 1.0;

    requireApproxEqual(
        count_upper_triangle_values_less_than_cutoffs(cutoffs, v),
        Eigen::VectorXd::Zero(2), 0.0);
  }
}

TEST_CASE("phis_matrix never returns NaN or negative values for degenerate "
          "pairs") {
  using micropraxis::proportionality::phis_matrix;

  SECTION("exactly anti-correlated pair (y = -x)") {
    Eigen::MatrixXd X = random_clr_like(10, 3, 1);
    X.col(1) = -X.col(0);

    const Eigen::MatrixXd phi = phis_matrix(X);
    require_phi_not_nan_or_negative(phi, 0, 1);
    require_phi_not_nan_or_negative(phi, 1, 0);
  }

  SECTION("two constant features give an undefined 0/0 pair") {
    Eigen::MatrixXd X(6, 3);
    X.col(0).setConstant(1.0);
    X.col(1).setConstant(2.0);
    X.col(2) << 0.1, -0.4, 0.3, 0.9, -0.2, -0.7;

    const Eigen::MatrixXd phi = phis_matrix(X);
    require_phi_not_nan_or_negative(phi, 0, 1);
  }

  SECTION("nearly anti-correlated pairs (y = -(1 + delta) * x)") {
    // var(x + y) = delta^2 * var(x), which for delta ~ 1e-9 is far below the
    // rounding error of (var_sum + 2 * C). The computed denominator can be 0
    // or slightly negative, so sweep many deltas / scales rather than relying
    // on one specific rounding outcome.
    for (double scale : {1.0, 1e3}) {
      for (int k = 0; k < 400; ++k) {
        const double delta = 1e-12 * k;
        CAPTURE(scale, k, delta);

        Eigen::MatrixXd X = random_clr_like(20, 3, 7);
        X.col(0) *= scale;
        X.col(1) = -(1.0 + delta) * X.col(0);

        const Eigen::MatrixXd phi = phis_matrix(X);
        require_phi_not_nan_or_negative(phi, 0, 1);
      }
    }
  }
}

TEST_CASE("estimate_phis accounting") {
  using micropraxis::proportionality::estimate_phis;
  using micropraxis::proportionality::phis_matrix;

  constexpr Eigen::Index n = 12;
  constexpr Eigen::Index p = 5;
  constexpr std::size_t R = 4;
  constexpr std::size_t permutations = 3; // deliberately != R

  std::vector<Eigen::MatrixXd> replicates;
  for (std::size_t r = 0; r < R; ++r)
    replicates.push_back(random_clr_like(n, p, 100 + r));

  SECTION("FDR is exactly 1 when every null and observed pair is a discovery") {
    // With a huge cutoff every null phi and every observed phi is "below" it,
    // so E[false discoveries] == discoveries regardless of the RNG stream.
    Eigen::VectorXd cutoffs(1);
    cutoffs << 1e300;

    SeededUniform rng(42);
    const auto result = estimate_phis(replicates, cutoffs, permutations, rng);

    REQUIRE_THAT(result.false_discovery_rates[0],
                 Catch::Matchers::WithinAbs(1.0, 1e-12));
  }

  SECTION("values are the element-wise mean of the per-replicate phis") {
    Eigen::VectorXd cutoffs(1);
    cutoffs << 0.5;

    Eigen::MatrixXd expected = Eigen::MatrixXd::Zero(p, p);
    for (const auto &rep : replicates)
      expected += phis_matrix(rep);
    expected /= static_cast<double>(R);

    SeededUniform rng(42);
    const auto result = estimate_phis(replicates, cutoffs, permutations, rng);
    requireApproxEqual(result.values, expected, 1e-12);
    require_no_finite_sentinel(result.values);
  }

  SECTION("variances are the sample variance ACROSS REPLICATES") {
    Eigen::VectorXd cutoffs(1);
    cutoffs << 0.5;

    Eigen::MatrixXd mean = Eigen::MatrixXd::Zero(p, p);
    for (const auto &rep : replicates)
      mean += phis_matrix(rep);
    mean /= static_cast<double>(R);

    Eigen::MatrixXd expected = Eigen::MatrixXd::Zero(p, p);
    for (const auto &rep : replicates)
      expected += (phis_matrix(rep) - mean).array().square().matrix();
    expected /= static_cast<double>(R - 1);

    SeededUniform rng(42);
    const auto result = estimate_phis(replicates, cutoffs, permutations, rng);
    requireApproxEqual(result.variances, expected, 1e-12);
  }

  SECTION("variances are finite when permutation_count == 1") {
    Eigen::VectorXd cutoffs(1);
    cutoffs << 0.5;

    SeededUniform rng(42);
    const auto result = estimate_phis(replicates, cutoffs, 1, rng);
    REQUIRE(result.variances.allFinite());
  }

  SECTION("a degenerate pair in every replicate is reported as Inf and NA "
          "variance") {
    std::vector<Eigen::MatrixXd> degenerate;
    for (std::size_t r = 0; r < 3; ++r) {
      Eigen::MatrixXd X = random_clr_like(n, 4, 200 + r);
      X.col(1) = -X.col(0); // phi(0, 1) has a zero denominator
      degenerate.push_back(X);
    }
    Eigen::VectorXd cutoffs(1);
    cutoffs << 0.5;

    SeededUniform rng(42);
    const auto result = estimate_phis(degenerate, cutoffs, 2, rng);
    INFO("mean phi(0, 1) = " << result.values(0, 1));
    REQUIRE(std::isinf(result.values(0, 1)));
    REQUIRE(result.values(0, 1) > 0.0);
    REQUIRE(std::isnan(result.variances(0, 1)));
    require_no_finite_sentinel(result.values);
  }

  SECTION("a pair degenerate in only some replicates is masked") {
    std::vector<Eigen::MatrixXd> mixed_replicates;
    for (std::size_t r = 0; r < 3; ++r) {
      Eigen::MatrixXd X = random_clr_like(n, 4, 300 + r);
      if (r == 0) {
        X.col(1) = -X.col(0);
      }
      mixed_replicates.push_back(X);
    }

    Eigen::VectorXd large_cutoff(1);
    large_cutoff << 1e300;

    SeededUniform rng(42);
    const auto result = estimate_phis(mixed_replicates, large_cutoff, 2, rng);

    REQUIRE(std::isinf(result.values(0, 1)));
    REQUIRE(result.values(0, 1) > 0.0);
    REQUIRE(std::isnan(result.variances(0, 1)));
    for (Eigen::Index j = 0; j < result.values.cols(); ++j) {
      for (Eigen::Index i = 0; i < result.values.rows(); ++i) {
        if ((i == 0 && j == 1) || (i == 1 && j == 0)) {
          continue;
        }
        REQUIRE(std::isfinite(result.values(i, j)));
        REQUIRE(std::isfinite(result.variances(i, j)));
      }
    }

    const Eigen::VectorXd discoveries = micropraxis::proportionality::detail::
        count_upper_triangle_values_less_than_cutoffs(large_cutoff,
                                                      result.values);
    REQUIRE(discoveries[0] == 5.0);
    require_no_finite_sentinel(result.values);
  }
}

TEST_CASE("estimate_phis_no_replicates accounting") {
  using micropraxis::proportionality::estimate_phis_no_replicates;

  SECTION("counts all discoveries below a sufficiently large cutoff") {
    Eigen::VectorXd cutoffs(1);
    cutoffs << 1e300;

    SeededUniform rng(42);
    const auto result =
        estimate_phis_no_replicates(random_clr_like(12, 5, 5), cutoffs, 3, rng);

    REQUIRE_THAT(result.false_discovery_rates[0],
                 Catch::Matchers::WithinAbs(1.0, 1e-12));
    require_no_finite_sentinel(result.values);
  }

  SECTION("returns positive infinity for degenerate pairs") {
    Eigen::MatrixXd X = random_clr_like(12, 4, 6);
    X.col(1) = -X.col(0);

    Eigen::VectorXd cutoffs(1);
    cutoffs << 1e299;

    SeededUniform rng(42);
    const auto result = estimate_phis_no_replicates(X, cutoffs, 3, rng);

    REQUIRE(std::isinf(result.values(0, 1)));
    REQUIRE(result.values(0, 1) > 0.0);
    for (Eigen::Index j = 0; j < result.values.cols(); ++j) {
      for (Eigen::Index i = 0; i < result.values.rows(); ++i) {
        if ((i == 0 && j == 1) || (i == 1 && j == 0)) {
          continue;
        }
        REQUIRE(std::isfinite(result.values(i, j)));
      }
    }
    require_no_finite_sentinel(result.values);
  }
}
