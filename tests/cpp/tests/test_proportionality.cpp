// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#include "test_helpers.h"
#include <Eigen/Dense>
#include <catch2/catch_test_macros.hpp>
#include <micropraxis/data.h>
#include <micropraxis/proportionality.h>

TEST_CASE("update_mean_and_M2") {
  using micropraxis::proportionality::detail::update_mean_and_M2;

  // M2 never grows when there is no variance in the stream.
  SECTION("M2 stays zero when all streamed values are identical") {
    Eigen::MatrixXd mean{{5.0}};
    Eigen::MatrixXd M2 = Eigen::MatrixXd::Zero(1, 1);

    update_mean_and_M2(mean, M2, Eigen::MatrixXd{{5.0}}, 1);
    update_mean_and_M2(mean, M2, Eigen::MatrixXd{{5.0}}, 2);

    requireApproxEqual(mean, Eigen::MatrixXd{{5.0}});
    requireApproxEqual(M2, Eigen::MatrixXd::Zero(1, 1));
  }

  // Mean tracking is correct independently of M2.
  SECTION("mean is correct after each streaming update") {
    // Stream: 1, 2, 3 -> mean = 2.0
    Eigen::MatrixXd mean{{1.0}};
    Eigen::MatrixXd M2 = Eigen::MatrixXd::Zero(1, 1);

    update_mean_and_M2(mean, M2, Eigen::MatrixXd{{2.0}}, 1);
    requireApproxEqual(mean, Eigen::MatrixXd{{1.5}});

    update_mean_and_M2(mean, M2, Eigen::MatrixXd{{3.0}}, 2);
    requireApproxEqual(mean, Eigen::MatrixXd{{2.0}});
  }

  // The M2 accumulation formula itself.
  SECTION("M2 accumulates to (n-1) * sample_variance for a 1x1 stream") {
    // Stream: 1, 2, 3 -- sample variance = 1, so M2 = (3-1)*1 = 2
    Eigen::MatrixXd mean{{1.0}};
    Eigen::MatrixXd M2 = Eigen::MatrixXd::Zero(1, 1);

    update_mean_and_M2(mean, M2, Eigen::MatrixXd{{2.0}}, 1);
    update_mean_and_M2(mean, M2, Eigen::MatrixXd{{3.0}}, 2);

    requireApproxEqual(M2, Eigen::MatrixXd{{2.0}});
  }

  // All elements are updated independently and the correct shape is preserved.
  SECTION("streaming updates on a matrix accumulate element-wise") {
    // Every element sees the stream: 0, 1, 2, 3
    // After 4 items: mean = 1.5, M2 = 5.0 (sample variance = 5/3)
    Eigen::MatrixXd mean = Eigen::MatrixXd::Zero(3, 2);
    Eigen::MatrixXd M2 = Eigen::MatrixXd::Zero(3, 2);

    for (int k = 1; k <= 3; ++k) {
      Eigen::MatrixXd x =
          Eigen::MatrixXd::Constant(3, 2, static_cast<double>(k));
      update_mean_and_M2(mean, M2, x, static_cast<long>(k));
    }

    requireApproxEqual(mean, Eigen::MatrixXd::Constant(3, 2, 1.5));
    requireApproxEqual(M2, Eigen::MatrixXd::Constant(3, 2, 5.0));
  }

  // End-to-end: M2/(n-1) agrees with the sample variance for a non-trivial
  // stream.
  SECTION("M2/(n-1) matches the two-pass sample variance") {
    // Stream: 2, 7, 3, 8 -- mean=5, squared deviations 9+4+4+9=26,
    // so M2=26 and sample variance=26/3.
    const std::vector<double> values = {2.0, 7.0, 3.0, 8.0};

    Eigen::MatrixXd mean{{values[0]}};
    Eigen::MatrixXd M2 = Eigen::MatrixXd::Zero(1, 1);

    for (std::size_t i = 1; i < values.size(); ++i) {
      update_mean_and_M2(mean, M2, Eigen::MatrixXd{{values[i]}},
                         static_cast<long>(i));
    }

    Eigen::VectorXd v(4);
    v << 2.0, 7.0, 3.0, 8.0;
    double ref_variance =
        (v.array() - v.mean()).square().sum() / (v.size() - 1);

    double n = static_cast<double>(values.size());
    Eigen::MatrixXd online_var = M2 / (n - 1.0);

    requireApproxEqual(mean, Eigen::MatrixXd{{5.0}});
    requireApproxEqual(online_var, Eigen::MatrixXd{{ref_variance}});
  }
}

TEST_CASE("phis_matrix computes proportionality values") {
  using micropraxis::proportionality::phis_matrix;

  // 10x5 matrix exercises all 10 off-diagonal pairs without any special
  // structure that might accidentally mask a bug.
  SECTION("returns a symmetric matrix with zero diagonal") {
    Eigen::MatrixXd X(10, 5);
    // clang-format off
    X << 0.3, -0.5,  0.1,  0.8, -0.7,
        -0.2,  0.4, -0.3,  0.1,  0.0,
         0.5, -0.1,  0.6, -0.4,  0.3,
        -0.8,  0.7, -0.2,  0.5, -0.6,
         0.1,  0.2,  0.4, -0.3,  0.8,
        -0.4, -0.6,  0.3,  0.2, -0.1,
         0.7,  0.0, -0.5, -0.7,  0.4,
        -0.1,  0.3,  0.2,  0.6, -0.5,
         0.6, -0.4, -0.1, -0.2,  0.2,
        -0.7,  0.0,  0.5,  0.4, -0.8;
    // clang-format on

    Eigen::MatrixXd result = phis_matrix(X);

    requireApproxEqual(result, result.transpose());
    for (Eigen::Index i = 0; i < result.rows(); ++i) {
      REQUIRE(result(i, i) == 0.0);
    }
  }

  // Meaningful case: feature 1 = 2 * feature 0, so the
  // variance-ratio definition gives phi(0, 1) = 1/9.
  SECTION("computes the variance ratio for proportional features") {
    Eigen::MatrixXd X(8, 3);
    // clang-format off
    X << 1.0,  2.0,  0.5,
         2.0,  4.0, -1.0,
         3.0,  6.0,  0.2,
        -1.0, -2.0,  0.8,
        -2.0, -4.0, -0.3,
         0.5,  1.0,  1.2,
        -0.5, -1.0, -0.7,
         1.5,  3.0,  0.1;
    // clang-format on

    Eigen::MatrixXd result = phis_matrix(X);

    REQUIRE_THAT(result(0, 1), Catch::Matchers::WithinAbs(1.0 / 9.0, 1e-12));
  }
}
