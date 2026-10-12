// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#include "micropraxis/logger_mock.h"
#include "test_helpers.h"
#include <Eigen/Dense>
#include <catch2/catch_test_macros.hpp>
#include <micropraxis/data.h>
#include <micropraxis/fit_aitchison.h>
#include <micropraxis/rng_normal.h>
#include <micropraxis/rng_uniform.h>
#include <type_traits>
#include <utility>

TEST_CASE("update mean") {
  SECTION("updating with same matrix doesn't change anything") {
    Eigen::MatrixXd a{{1, 1}, {1, 1}, {1, 1}};
    const Eigen::MatrixXd b{{1, 1}, {1, 1}, {1, 1}};

    micropraxis::fit_aitchison::detail::update_mean(a, b, 1);

    requireApproxEqual(a, b);
  }

  SECTION("streaming updates") {
    // 1st item in the stream
    Eigen::MatrixXd a{{1, 2}, {3, 4}, {5, 6}};
    // 2nd item in the stream
    const Eigen::MatrixXd b{{3, 4}, {5, 6}, {7, 8}};
    // 3rd item in the stream
    const Eigen::MatrixXd c{{5, 6}, {7, 8}, {9, 10}};
    // 4th item in the stream
    const Eigen::MatrixXd d{{7, 8}, {9, 10}, {11, 12}};

    // 1st update with 2nd item in stream
    micropraxis::fit_aitchison::detail::update_mean(a, b, 1);
    const Eigen::MatrixXd expected1{{2, 3}, {4, 5}, {6, 7}};
    requireApproxEqual(a, expected1);

    // 2nd update with 3rd item in stream
    micropraxis::fit_aitchison::detail::update_mean(a, c, 2);
    const Eigen::MatrixXd expected2{{3, 4}, {5, 6}, {7, 8}};
    requireApproxEqual(a, expected2);

    // 3rd update, 4th item in stream
    micropraxis::fit_aitchison::detail::update_mean(a, d, 3);
    const Eigen::MatrixXd expected3{{4, 5}, {6, 7}, {8, 9}};
    requireApproxEqual(a, expected3);
  }

  SECTION("in a loop works") {
    const Eigen::MatrixXd start{{0, 1}, {2, 3}, {4, 5}};
    Eigen::MatrixXd a{{0, 1}, {2, 3}, {4, 5}};

    for (int i = 1; i < 10; ++i) {
      Eigen::MatrixXd b = start.array() + i;

      micropraxis::fit_aitchison::detail::update_mean(a, b, i);
    }

    const Eigen::MatrixXd expected{{4.5, 5.5}, {6.5, 7.5}, {8.5, 9.5}};
    requireApproxEqual(a, expected);
  }
}

TEST_CASE("remove_at") {
  // Non-trivial size; unequal element values catch index-off-by-one bugs.
  const Eigen::VectorXd v{{10, 20, 30, 40}};

  SECTION("output size is input size minus one") {
    const Eigen::VectorXd result =
        micropraxis::fit_aitchison::detail::remove_at(v, 0);
    REQUIRE(result.size() == v.size() - 1);
  }

  SECTION("remove first element") {
    const Eigen::VectorXd expected{{20, 30, 40}};
    const Eigen::VectorXd result =
        micropraxis::fit_aitchison::detail::remove_at(v, 0);
    requireApproxEqual(result, expected);
  }

  SECTION("remove middle element") {
    const Eigen::VectorXd expected{{10, 30, 40}};
    const Eigen::VectorXd result =
        micropraxis::fit_aitchison::detail::remove_at(v, 1);
    requireApproxEqual(result, expected);
  }

  SECTION("remove last element") {
    const Eigen::VectorXd expected{{10, 20, 30}};
    const Eigen::VectorXd result =
        micropraxis::fit_aitchison::detail::remove_at(v, 3);
    requireApproxEqual(result, expected);
  }

  SECTION("single element vector returns empty vector") {
    const Eigen::VectorXd single{{42}};
    const Eigen::VectorXd result =
        micropraxis::fit_aitchison::detail::remove_at(single, 0);
    REQUIRE(result.size() == 0);
  }

  SECTION("does not modify the vector") {
    const Eigen::VectorXd original{{10, 20, 30, 40}};
    Eigen::VectorXd copy = original;
    micropraxis::fit_aitchison::detail::remove_at(copy, 1);
    requireApproxEqual(copy, original);
  }
}

TEST_CASE("fit aitchison at least doesn't break when you call it") {
  // 4 taxa, 3 samples
  const Eigen::MatrixXd count_data{
      {1, 2, 3}, {4, 0, 6}, {0, 8, 9}, {10, 11, 0}};
  assert(count_data.rows() == 4 && count_data.cols() == 3);
  auto counts = micropraxis::data::Counts(std::move(count_data));
  const Eigen::Index base_taxa_index = 1;
  // d <- data.frame(group = c('A', 'B', 'C')); model.matrix(~group, d)[, -1]
  // 3 samples and 2 variables (because it's dummy encoded)
  const Eigen::MatrixXd covariates_data{{0, 0}, {1, 0}, {0, 1}};
  assert(covariates_data.rows() == 3 && covariates_data.cols() == 2);
  auto covariates = micropraxis::data::Covariates(std::move(covariates_data));

  const int em_iterations = 4;
  const int em_burn = 2;
  const double step_size = 0.01;
  const int mc_iterations = 100;
  const int mc_burn = 50;
  const double zero_replacement_value = 0.5;
  const micropraxis::RngNormal rng_normal;
  const micropraxis::RngUniform rng_uniform;
  const micropraxis::LoggerMock logger;

  SECTION("it doesn't throw or anything") {
    REQUIRE_NOTHROW(micropraxis::fit_aitchison::fit_aitchison(
        counts, base_taxa_index, covariates, em_iterations, em_burn, step_size,
        mc_iterations, mc_burn, zero_replacement_value, rng_normal, rng_uniform,
        logger));
  }

  // I had a use after free bug that this should pick up.
  SECTION("call it again and again, with the same inputs") {
    micropraxis::fit_aitchison::fit_aitchison(
        counts, base_taxa_index, covariates, em_iterations, em_burn, step_size,
        mc_iterations, mc_burn, zero_replacement_value, rng_normal, rng_uniform,
        logger);

    micropraxis::fit_aitchison::fit_aitchison(
        counts, base_taxa_index, covariates, em_iterations, em_burn, step_size,
        mc_iterations, mc_burn, zero_replacement_value, rng_normal, rng_uniform,
        logger);
  }
}

TEST_CASE("testing assumptions") {
  SECTION("assignment operator deep copies") {
    Eigen::MatrixXd a{{1, 1}, {1, 1}, {1, 1}};
    Eigen::MatrixXd b = a;

    b(0, 0) = 0;

    REQUIRE(a(0, 0) == 1);
    REQUIRE(b(0, 0) == 0);
  }
}


TEST_CASE("DivNet coefficient access remains const protected") {
  using Coefficients = micropraxis::data::OlsCoefficients;
  using Matrix = Eigen::MatrixXd;

  static_assert(
    std::is_same<decltype(std::declval<const Coefficients &>().data()),
                 const Matrix &>::value,
                 "Const coefficients must return a read-only matrix reference");
  static_assert(
    !std::is_assignable<
      decltype(std::declval<const Coefficients &>().data()(0, 0)),
      double>::value,
      "Elements of const coefficients must not be writable");
  SUCCEED("Const access is checked during compilation");
}

TEST_CASE("DivNet coefficient averaging updates stored values") {
  using namespace micropraxis;
  using Matrix = Eigen::MatrixXd;

  const auto covariates =
    data::Covariates(
      Matrix{{-1.0, -1.0}, {-1.0, 1.0},
       {1.0, -1.0}, {1.0, 1.0}})
         .centered_by_variable();
       auto make_coefficients = [&](double multiplier) {
         const Matrix coefficients =
           multiplier * Matrix{{1.0, 10.0}, {2.0, 20.0}};
         const Matrix logratios =
           (covariates.data() * coefficients).transpose();
         return data::OlsCoefficients::solve(covariates,
                                             data::AlrData(logratios));
       };
       auto coefficients = make_coefficients(1.0);
       const Matrix original{{1.0, 10.0}, {2.0, 20.0}};

       SECTION("a copy remains independent") {
         Matrix copy = coefficients.data();
         copy(0, 0) = 99.0;
         REQUIRE(copy(0, 0) == 99.0);
         requireApproxEqual(coefficients.data(), original);
       }

       SECTION("every retained matrix contributes to the mean") {
         const Matrix &read_only_view = coefficients.data();
         fit_aitchison::detail::update_mean(
           coefficients, make_coefficients(3.0), 1);
         requireApproxEqual(coefficients.data(),
                            Matrix{{2.0, 20.0}, {4.0, 40.0}});

         fit_aitchison::detail::update_mean(
           coefficients, make_coefficients(5.0), 2);
         const Matrix expected{{3.0, 30.0}, {6.0, 60.0}};
         requireApproxEqual(coefficients.data(), expected);
         requireApproxEqual(read_only_view, expected);

         const Matrix expected_logratios =
           (covariates.data() * expected).transpose();
         requireApproxEqual(coefficients.apply(covariates), expected_logratios);
         REQUIRE(coefficients.sample_count() == 4);

         // Sanity check that read only ref still works as expected
         // const auto &read_only_coefficients = coefficients;
         // read_only_coefficients.data()(0, 0) = 99.0;

       }
}
