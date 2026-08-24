// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#include "test_helpers.h"
#include <Eigen/Dense>
#include <catch2/catch_test_macros.hpp>
#include <micropraxis/data.h>
#include <micropraxis/transforms.h>
#include <random>

// ---------------------------------------------------------------------------
// Local test helper
// ---------------------------------------------------------------------------

// Counts -> relative abundances (proportions).
// Rows are taxa, columns are samples.
// Zeros are replaced with zero_replacement_value before normalising.
static Eigen::MatrixXd proportions(const micropraxis::data::Counts &counts,
                                   const double zero_replacement_value) {
  Eigen::MatrixXd zero_replaced = counts.data();

  for (Eigen::Index j = 0; j < zero_replaced.cols(); ++j) {
    for (Eigen::Index i = 0; i < zero_replaced.rows(); ++i) {
      if (zero_replaced(i, j) == 0) {
        zero_replaced(i, j) = zero_replacement_value;
      }
    }
  }

  // 1 x samples
  auto col_sums = zero_replaced.array().colwise().sum();

  // Broadcast division of each row by the column sums
  return zero_replaced.array().rowwise() / col_sums;
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

TEST_CASE("alr: additive log ratio matches R") {
  Eigen::MatrixXd count_data{{1, 11}, {2, 0}, {0, 13}, {4, 14}};
  REQUIRE(count_data.rows() == 4);
  REQUIRE(count_data.cols() == 2);
  auto counts = micropraxis::data::Counts(std::move(count_data));

  SECTION("base index: 1st taxa") {
    Eigen::MatrixXd expected{{0.6931472, -3.0910425},
                             {-0.6931472, 0.1670541},
                             {1.3862944, 0.2411621}};

    micropraxis::data::AlrData result =
        micropraxis::transforms::alr(counts, 0, 0.5);

    requireApproxEqual(result, expected);
  }

  SECTION("base index: 2nd taxa") {
    Eigen::MatrixXd expected{
        {-0.6931472, 3.091042}, {-1.3862944, 3.258097}, {0.6931472, 3.332205}};

    micropraxis::data::AlrData result =
        micropraxis::transforms::alr(counts, 1, 0.5);

    requireApproxEqual(result, expected);
  }

  SECTION("base index: 3rd taxa") {
    Eigen::MatrixXd expected{{0.6931472, -0.16705408},
                             {1.3862944, -3.25809654},
                             {2.0794415, 0.07410797}};

    micropraxis::data::AlrData result =
        micropraxis::transforms::alr(counts, 2, 0.5);

    requireApproxEqual(result, expected);
  }

  SECTION("base index: 4th taxa") {
    Eigen::MatrixXd expected{{-1.3862944, -0.24116206},
                             {-0.6931472, -3.33220451},
                             {-2.0794415, -0.07410797}};

    micropraxis::data::AlrData result =
        micropraxis::transforms::alr(counts, 3, 0.5);

    requireApproxEqual(result, expected);
  }
}

TEST_CASE("m -> alr -> to_composition_matrix == proportions(m)") {
  SECTION("specific test case") {
    const double zero_replacement_value = 0.5;
    const Eigen::Index base_taxa = 0;
    Eigen::MatrixXd count_data{{1, 11}, {2, 0}, {0, 13}, {4, 14}};
    auto counts = micropraxis::data::Counts(std::move(count_data));
    micropraxis::data::AlrData m_alr =
        micropraxis::transforms::alr(counts, base_taxa, zero_replacement_value);
    Eigen::MatrixXd result =
        micropraxis::transforms::to_composition_matrix(m_alr, base_taxa);

    Eigen::MatrixXd expected = proportions(counts, zero_replacement_value);

    requireApproxEqual(result, expected);
  }

  SECTION("property-like test") {
    const double zero_replacement_value = 0.5;
    const Eigen::Index base_taxa = 0;

    std::random_device rd;
    std::mt19937 gen(rd());
    std::uniform_int_distribution<> distr(0, 1000);

    for (int i = 0; i < 1000; ++i) {
      Eigen::MatrixXd count_data = Eigen::MatrixXd::Zero(5, 3);
      for (Eigen::Index j = 0; j < count_data.cols(); ++j) {
        for (Eigen::Index k = 0; k < count_data.rows(); ++k) {
          if (count_data(k, j) == 0) {
            count_data(k, j) = distr(gen);
          }
        }
      }
      auto counts = micropraxis::data::Counts(std::move(count_data));

      micropraxis::data::AlrData m_alr = micropraxis::transforms::alr(
          counts, base_taxa, zero_replacement_value);
      const Eigen::MatrixXd result =
          micropraxis::transforms::to_composition_matrix(m_alr, base_taxa);

      const Eigen::MatrixXd expected =
          proportions(counts, zero_replacement_value);

      requireApproxEqual(result, expected);
    }
  }
}
