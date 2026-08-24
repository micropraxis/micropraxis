// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#pragma once
#include <Eigen/Dense>
#include <catch2/catch_test_macros.hpp>
#include <catch2/matchers/catch_matchers.hpp>
#include <catch2/matchers/catch_matchers_floating_point.hpp>
#include <micropraxis/data.h>

// Check two matrices/vectors are element-wise within `tol`.
//
// Eigen's VectorXd and RowVectorXd are specialisations of MatrixXd and will
// convert implicitly, so this single overload covers all dense matrix types.
inline void requireApproxEqual(const Eigen::MatrixXd &result,
                               const Eigen::MatrixXd &expected,
                               double tol = 1e-6) {
  REQUIRE(result.rows() == expected.rows());
  REQUIRE(result.cols() == expected.cols());

  for (int j = 0; j < result.cols(); ++j) {
    for (int i = 0; i < result.rows(); ++i) {
      INFO("Mismatch at (" << i << ", " << j << "): " << result(i, j) << " vs "
                           << expected(i, j));
      REQUIRE_THAT(result(i, j),
                   Catch::Matchers::WithinAbs(expected(i, j), tol));
    }
  }
}

// Convenience overload so callers don't have to write result.data() everywhere.
inline void requireApproxEqual(const micropraxis::data::AlrData &result,
                               const Eigen::MatrixXd &expected,
                               double tol = 1e-6) {
  requireApproxEqual(result.data(), expected, tol);
}
