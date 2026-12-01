// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#include "test_helpers.h"
#include <Eigen/Dense>
#include <catch2/catch_test_macros.hpp>
#include <micropraxis/data.h>

// ===========================================================================
// detail:: free functions
// ===========================================================================

TEST_CASE("column_means") {
  // Non-square: 2 rows, 3 cols. Unequal row/col counts catch orientation bugs.
  Eigen::MatrixXd m{{1, 2, 3}, {4, 5, 6}};

  SECTION("shape is 1 x cols") {
    const Eigen::RowVectorXd result =
        micropraxis::data::detail::column_means(m);
    REQUIRE(result.rows() == 1);
    REQUIRE(result.cols() == 3);
  }

  SECTION("values are means along each column") {
    // col 0: (1+4)/2=2.5, col 1: (2+5)/2=3.5, col 2: (3+6)/2=4.5
    const Eigen::RowVectorXd expected{{2.5, 3.5, 4.5}};
    const Eigen::RowVectorXd result =
        micropraxis::data::detail::column_means(m);
    requireApproxEqual(result, expected);
  }
}

TEST_CASE("row_means") {
  // Non-square: 2 rows, 3 cols.
  Eigen::MatrixXd m{{1, 2, 3}, {4, 5, 6}};

  SECTION("shape is rows x 1") {
    const Eigen::VectorXd result = micropraxis::data::detail::row_means(m);
    REQUIRE(result.rows() == 2);
    REQUIRE(result.cols() == 1);
  }

  SECTION("values are means along each row") {
    // row 0: (1+2+3)/3=2, row 1: (4+5+6)/3=5
    const Eigen::VectorXd expected{{2.0}, {5.0}};
    const Eigen::VectorXd result = micropraxis::data::detail::row_means(m);
    requireApproxEqual(result, expected);
  }
}

TEST_CASE("center_columns") {
  // Non-square: 2 rows, 3 cols.
  Eigen::MatrixXd m{{1, 2, 3}, {4, 5, 6}};

  SECTION("output shape matches input") {
    const Eigen::MatrixXd result = micropraxis::data::detail::center_columns(m);
    REQUIRE(result.rows() == m.rows());
    REQUIRE(result.cols() == m.cols());
  }

  SECTION("each column has zero mean after centering") {
    const Eigen::MatrixXd result = micropraxis::data::detail::center_columns(m);
    const Eigen::RowVectorXd col_means =
        micropraxis::data::detail::column_means(result);
    const Eigen::RowVectorXd zeros = Eigen::RowVectorXd::Zero(m.cols());
    requireApproxEqual(col_means, zeros);
  }

  SECTION("values are correct") {
    // col means: [2.5, 3.5, 4.5]
    // row 0: [1-2.5, 2-3.5, 3-4.5] = [-1.5, -1.5, -1.5]
    // row 1: [4-2.5, 5-3.5, 6-4.5] = [ 1.5,  1.5,  1.5]
    const Eigen::MatrixXd expected{{-1.5, -1.5, -1.5}, {1.5, 1.5, 1.5}};
    const Eigen::MatrixXd result = micropraxis::data::detail::center_columns(m);
    requireApproxEqual(result, expected);
  }
}

TEST_CASE("center_rows") {
  // Non-square: 2 rows, 3 cols.
  Eigen::MatrixXd m{{1, 2, 3}, {4, 5, 6}};

  SECTION("output shape matches input") {
    const Eigen::MatrixXd result = micropraxis::data::detail::center_rows(m);
    REQUIRE(result.rows() == m.rows());
    REQUIRE(result.cols() == m.cols());
  }

  SECTION("each row has zero mean after centering") {
    const Eigen::MatrixXd result = micropraxis::data::detail::center_rows(m);
    const Eigen::VectorXd r_means =
        micropraxis::data::detail::row_means(result);
    const Eigen::VectorXd zeros = Eigen::VectorXd::Zero(m.rows());
    requireApproxEqual(r_means, zeros);
  }

  SECTION("values are correct") {
    // row means: [2, 5]
    // row 0: [1-2, 2-2, 3-2] = [-1,  0,  1]
    // row 1: [4-5, 5-5, 6-5] = [-1,  0,  1]
    const Eigen::MatrixXd expected{{-1, 0, 1}, {-1, 0, 1}};
    const Eigen::MatrixXd result = micropraxis::data::detail::center_rows(m);
    requireApproxEqual(result, expected);
  }
}

// ===========================================================================
// Counts
// ===========================================================================

TEST_CASE("Counts") {
  // 4 taxa, 3 samples -- non-square so row/col mix-ups are caught.
  Eigen::MatrixXd m{{1, 2, 3}, {4, 5, 6}, {7, 8, 9}, {10, 11, 12}};
  const auto counts = micropraxis::data::Counts(m);

  SECTION("taxa_count returns number of rows") {
    REQUIRE(counts.taxa_count() == 4);
  }

  SECTION("sample_count returns number of cols") {
    REQUIRE(counts.sample_count() == 3);
  }

  SECTION("taxa(i) returns the i-th taxa as a row vector") {
    // taxa 0 is row 0: {1, 2, 3}
    const Eigen::RowVectorXd expected0{{1.0, 2.0, 3.0}};
    requireApproxEqual(counts.taxa(0), expected0);

    // taxa 3 is row 3: {10, 11, 12}
    const Eigen::RowVectorXd expected3{{10.0, 11.0, 12.0}};
    requireApproxEqual(counts.taxa(3), expected3);
  }

  SECTION("sample(i) returns the i-th sample as a column vector") {
    // sample 0 is col 0: {1, 4, 7, 10}
    const Eigen::VectorXd expected0{{1.0, 4.0, 7.0, 10.0}};
    requireApproxEqual(counts.sample(0), expected0);

    // sample 2 is col 2: {3, 6, 9, 12}
    const Eigen::VectorXd expected2{{3.0, 6.0, 9.0, 12.0}};
    requireApproxEqual(counts.sample(2), expected2);
  }
}

// ===========================================================================
// CovarianceMatrix
// ===========================================================================

TEST_CASE("CovarianceMatrix must be square") {
  SECTION("if it is square, we're all good") {
    REQUIRE_NOTHROW(
        micropraxis::data::CovarianceMatrix(Eigen::MatrixXd::Zero(3, 3)));
  }

  SECTION("if it is NOT square, it throws") {
    REQUIRE_THROWS_AS(
        micropraxis::data::CovarianceMatrix(Eigen::MatrixXd::Zero(2, 3)),
        micropraxis::Error);
  }
}

TEST_CASE("CovarianceMatrix::Zero") {
  const auto sigma = micropraxis::data::CovarianceMatrix::Zero(4);

  SECTION("taxa_count is correct") { REQUIRE(sigma.taxa_count() == 4); }

  SECTION("data is all zeros") {
    requireApproxEqual(sigma.data(), Eigen::MatrixXd::Zero(4, 4));
  }
}

TEST_CASE("CovarianceMatrix::reciprocal_diagonal") {
  // Diagonal matrix: easy to read off expected values.
  // diagonal = {2, 4, 8}  ->  reciprocal = {0.5, 0.25, 0.125}
  Eigen::MatrixXd m = Eigen::MatrixXd::Zero(3, 3);
  m(0, 0) = 2.0;
  m(1, 1) = 4.0;
  m(2, 2) = 8.0;
  const auto sigma = micropraxis::data::CovarianceMatrix(std::move(m));

  SECTION("result length equals taxa_count") {
    REQUIRE(sigma.reciprocal_diagonal().size() == sigma.taxa_count());
  }

  SECTION("each entry is 1 / sigma(i,i)") {
    const Eigen::VectorXd expected{{0.5, 0.25, 0.125}};
    requireApproxEqual(sigma.reciprocal_diagonal(), expected);
  }
}

// ===========================================================================
// Covariates / CenteredCovariates
// ===========================================================================

TEST_CASE("Covariates::centered_by_variable") {
  // 3 samples, 2 variables.
  // variable 0 values: {1, 2, 3} -> mean 2 -> centered: {-1,  0,  1}
  // variable 1 values: {4, 5, 6} -> mean 5 -> centered: {-1,  0,  1}
  Eigen::MatrixXd m{{1, 4}, {2, 5}, {3, 6}};
  const auto covariates = micropraxis::data::Covariates(m);
  const auto centered = covariates.centered_by_variable();

  SECTION("sample_count and variable_count are preserved") {
    REQUIRE(centered.sample_count() == 3);
    REQUIRE(centered.variable_count() == 2);
  }

  SECTION("each variable (column) has zero mean") {
    const Eigen::RowVectorXd col_means =
        micropraxis::data::detail::column_means(centered.data());
    requireApproxEqual(col_means, Eigen::RowVectorXd::Zero(2));
  }

  SECTION("values are correct") {
    const Eigen::MatrixXd expected{{-1, -1}, {0, 0}, {1, 1}};
    requireApproxEqual(centered.data(), expected);
  }
}

// ===========================================================================
// AlrData
// ===========================================================================

// Note that this test data isn't actually ALR transformed. That is, we don't
// test any invariants of the transform itself. So, a user could in theory
// build an invalid instance of this class. We mainly use it internally
// though...
//

TEST_CASE("AlrData: dimensions") {
  // 2 transformed taxa (= 3 full taxa), 4 samples
  Eigen::MatrixXd m{{1, 2, 3, 4}, {5, 6, 7, 8}};
  const auto alr = micropraxis::data::AlrData(m);

  REQUIRE(alr.transformed_taxa_count() == 2);
  REQUIRE(alr.full_taxa_count() == 3);
  REQUIRE(alr.sample_count() == 4);
}

TEST_CASE("AlrData: taxa and sample accessors") {
  // 2 transformed taxa, 3 samples
  Eigen::MatrixXd m{{1, 2, 3}, {4, 5, 6}};
  const auto alr = micropraxis::data::AlrData(m);

  SECTION("taxa(i) returns the i-th taxa as a row vector") {
    const Eigen::RowVectorXd expected{{1.0, 2.0, 3.0}};
    requireApproxEqual(alr.taxa(0), expected);
  }

  SECTION("sample(i) returns the i-th sample as a column vector") {
    const Eigen::VectorXd expected{{1.0, 4.0}};
    requireApproxEqual(alr.sample(0), expected);
  }
}

// TODO: make non square
TEST_CASE("AlrData::taxa_means") {
  // taxa 0: {1, 3} -> mean 2
  // taxa 1: {2, 8} -> mean 5
  Eigen::MatrixXd m{{1, 3}, {2, 8}};
  const auto alr = micropraxis::data::AlrData(m);
  const Eigen::VectorXd result = alr.taxa_means();

  SECTION("result length equals transformed_taxa_count") {
    REQUIRE(result.size() == alr.transformed_taxa_count());
  }

  SECTION("values are correct") {
    const Eigen::VectorXd expected{{2.0, 5.0}};
    requireApproxEqual(result, expected);
  }
}

// TODO: make non square
TEST_CASE("AlrData::centered_by_taxa") {
  // taxa 0: {1, 3} -> mean 2 -> centered: {-1,  1}
  // taxa 1: {2, 8} -> mean 5 -> centered: {-3,  3}
  Eigen::MatrixXd m{{1, 3}, {2, 8}};
  const auto alr = micropraxis::data::AlrData(m);
  const auto centered = alr.centered_by_taxa();

  SECTION("shape is preserved") {
    REQUIRE(centered.transformed_taxa_count() == alr.transformed_taxa_count());
    REQUIRE(centered.sample_count() == alr.sample_count());
  }

  SECTION("each taxon (row) has zero mean after centering") {
    const Eigen::VectorXd row_means =
        micropraxis::data::detail::row_means(centered.data());
    requireApproxEqual(row_means,
                       Eigen::VectorXd::Zero(alr.transformed_taxa_count()));
  }

  SECTION("values are correct") {
    const Eigen::MatrixXd expected{{-1, 1}, {-3, 3}};
    requireApproxEqual(centered, expected);
  }
}

TEST_CASE("AlrData::expected_logratios (no covariates)") {
  // taxa 0: {1, 3} -> mean 2 -> broadcast: {{2, 2}}
  // taxa 1: {2, 8} -> mean 5 -> broadcast: {{5, 5}}
  Eigen::MatrixXd m{{1, 3}, {2, 8}};
  const auto alr = micropraxis::data::AlrData(m);
  const auto result = alr.expected_logratios();

  SECTION("shape matches input") {
    REQUIRE(result.transformed_taxa_count() == alr.transformed_taxa_count());
    REQUIRE(result.sample_count() == alr.sample_count());
  }

  SECTION(
      "every column is identical (the taxa means broadcast across samples)") {
    // Both columns should be equal to the taxa-means vector.
    requireApproxEqual(result.data().col(0), result.data().col(1));
  }

  SECTION("values are the taxa means, broadcast across samples") {
    const Eigen::MatrixXd expected{{2.0, 2.0}, {5.0, 5.0}};
    requireApproxEqual(result, expected);
  }
}

// TODO: double check this too
TEST_CASE("AlrData::taxa_covariance") {
  // 2 taxa, 3 samples.
  // taxa 0: {1, 3, 5} -> mean 3, centered: {-2,  0,  2}
  // taxa 1: {2, 4, 6} -> mean 4, centered: {-2,  0,  2}
  //
  // sigma = (centered * centered^T) / (3 - 1)
  //       = {{(-2)^2 + 0 + 2^2,   (-2)(-2) + 0 + (2)(2)},
  //           {(-2)(-2) + 0 + (2)(2),   (-2)^2 + 0 + 2^2}} / 2
  //       = {{8, 8}, {8, 8}} / 2
  //       = {{4, 4}, {4, 4}}
  Eigen::MatrixXd m{{1, 3, 5}, {2, 4, 6}};
  const auto alr = micropraxis::data::AlrData(m);
  const auto sigma = alr.taxa_covariance();

  SECTION("result is square with side length transformed_taxa_count") {
    REQUIRE(sigma.taxa_count() == alr.transformed_taxa_count());
  }

  SECTION("values are correct") {
    const Eigen::MatrixXd expected{{4.0, 4.0}, {4.0, 4.0}};
    requireApproxEqual(sigma.data(), expected);
  }
}

TEST_CASE("AlrData::operator+") {
  const auto a =
      micropraxis::data::AlrData(Eigen::MatrixXd{{1.0, 2.0}, {3.0, 4.0}});
  const auto b =
      micropraxis::data::AlrData(Eigen::MatrixXd{{10.0, 20.0}, {30.0, 40.0}});

  SECTION("element-wise sum is correct") {
    const Eigen::MatrixXd expected{{11.0, 22.0}, {33.0, 44.0}};
    requireApproxEqual(a + b, expected);
  }

  SECTION("throws on sample-count mismatch") {
    const auto c = micropraxis::data::AlrData(
        Eigen::MatrixXd{{1.0, 2.0, 3.0}, {4.0, 5.0, 6.0}});
    REQUIRE_THROWS_AS(a + c, micropraxis::Error);
  }

  SECTION("throws on taxa-count mismatch") {
    const auto d = micropraxis::data::AlrData(Eigen::MatrixXd{{1.0, 2.0}});
    REQUIRE_THROWS_AS(a + d, micropraxis::Error);
  }
}

TEST_CASE("AlrData::operator-") {
  const auto a =
      micropraxis::data::AlrData(Eigen::MatrixXd{{1.0, 2.0}, {3.0, 4.0}});
  const auto b =
      micropraxis::data::AlrData(Eigen::MatrixXd{{10.0, 20.0}, {30.0, 40.0}});

  SECTION("element-wise difference is correct") {
    const Eigen::MatrixXd expected{{-9.0, -18.0}, {-27.0, -36.0}};
    requireApproxEqual(a - b, expected);
  }

  SECTION("throws on dimension mismatch") {
    const auto c = micropraxis::data::AlrData(
        Eigen::MatrixXd{{1.0, 2.0, 3.0}, {4.0, 5.0, 6.0}});
    REQUIRE_THROWS_AS(a - c, micropraxis::Error);
  }
}

// ============================================================================
// OlsCoefficients
// ============================================================================

TEST_CASE("OlsCoefficients::solve") {
  // To fill this in, generate oracle values from R:
  //
  //   # Covariates matrix: n_samples rows, n_variables cols.
  //   X <- matrix(c(...), nrow = n_samples, ncol = n_variables)
  //   X_c <- scale(X, scale = FALSE)       # center each variable (column)
  //
  //   # Centered log-ratio matrix: (n_taxa - 1) rows, n_samples cols.
  //   # The C++ code calls centered_by_taxa() before passing to solve(), so
  //   # the input should already have zero row means.
  //   Y   <- matrix(c(...), nrow = n_taxa - 1, ncol = n_samples)
  //   Y_c <- Y - rowMeans(Y)
  //
  //   # OLS coefficients -- shape: (n_variables x (n_taxa - 1))
  //   b <- qr.solve(X_c, t(Y_c))
  //   # equivalently:
  //   b <- lm.fit(X_c, t(Y_c))$coefficients
  //
  // Then in C++:
  //   auto covariates = micropraxis::data::Covariates(X_matrix);
  //   auto X_c        = covariates.centered_by_variable();
  //   auto Y_c        = micropraxis::data::AlrData(Y_c_matrix);
  //   auto result     = micropraxis::data::OlsCoefficients::solve(X_c, Y_c);
  //   requireApproxEqual(result.data(), expected_b);

  SKIP("TODO: fill in with R oracle data");
}

// ============================================================================
// expected_logratios with covariates
// ============================================================================

TEST_CASE("expected_logratios with covariates") {
  // To fill this in, generate oracle values from R (mirrors the DivNet
  // derivation):
  //
  //   # Count matrix: n_taxa rows, n_samples cols.
  //   W <- matrix(c(...), nrow = n_taxa, ncol = n_samples)
  //
  //   # ALR-transform (using the same base taxon and epsilon as the C++ call):
  //   props <- (W + epsilon) / colSums(W + epsilon)
  //   Y     <- log(props[-base_taxon, ] / props[base_taxon, ])
  //            # shape: (n_taxa - 1) x n_samples
  //
  //   # Taxa means and centered Y:
  //   b0  <- rowMeans(Y)
  //   Y_c <- Y - b0           # row-center
  //
  //   # Design matrix (already in whatever coding scheme you want):
  //   X   <- model.matrix(~ group, data = d)[, -1]
  //   X_c <- scale(X, scale = FALSE)
  //
  //   # OLS and expected log-ratios:
  //   b   <- qr.solve(X_c, t(Y_c))
  //   eY  <- b0 + t(X_c %*% b)   # shape: (n_taxa - 1) x n_samples
  //
  // Then in C++:
  //   auto counts     = micropraxis::data::Counts(W_matrix);
  //   auto alr_data   =
  //       micropraxis::transforms::alr(counts, base_taxon, epsilon);
  //   auto covariates = micropraxis::data::Covariates(X_matrix);
  //   auto X_c        = covariates.centered_by_variable();
  //   auto result     = micropraxis::data::expected_logratios(alr_data, X_c);
  //   requireApproxEqual(result, expected_eY);

  SKIP("TODO: fill in with R oracle data");
}
