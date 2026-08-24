// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#pragma once

#include "micropraxis/data.h"
#include <Eigen/Dense>

namespace micropraxis {

namespace transforms {

// NOTE: `base` is 0-indexed
inline data::AlrData alr(const data::Counts &W, const Eigen::Index base,
                         const double zero_replacement_value) {
  assert(base >= 0);
  int rows = W.taxa_count();
  int cols = W.sample_count();

  // TODO: epsilon check for zero?
  Eigen::MatrixXd taxa = W.data().unaryExpr([zero_replacement_value](double x) {
    return x == 0.0 ? zero_replacement_value : x;
  });

  // Divide every row by the base row, then take log
  Eigen::RowVectorXd base_row = taxa.row(base);
  // Broadcasts the division of each row by the base row
  Eigen::MatrixXd transformed =
      (taxa.array().rowwise() / base_row.array()).log();

  // Stitch together the rows above and below `base`
  Eigen::MatrixXd result(rows - 1, cols);
  if (base > 0) {
    result.topRows(base) = transformed.topRows(base);
  }

  // TODO: double check this
  if (base < rows - 1) {
    result.bottomRows(rows - 1 - base) =
        transformed.bottomRows(rows - 1 - base);
  }

  assert(result.rows() == rows - 1);
  assert(result.cols() == cols);

  return data::AlrData(std::move(result));
}

// TODO: use the internal methods of logratios?
// TODO: this would be way simpler with for loop
/// logratios is (NT-1) x NS
inline Eigen::MatrixXd to_composition_matrix(const data::AlrData &logratios,
                                             const Eigen::Index base_taxa) {

  auto logratios_data = logratios.data();

  int taxa_count = logratios_data.rows() + 1;
  int sample_count = logratios_data.cols();

  Eigen::MatrixXd result = Eigen::MatrixXd::Zero(taxa_count, sample_count);

  // Rows before the base taxon
  if (base_taxa > 0) {
    result.topRows(base_taxa) = logratios_data.topRows(base_taxa).array().exp();
  }

  // Base taxon row is all ones
  result.row(base_taxa).setOnes();

  // Rows after the base taxon
  int rows_after = taxa_count - 1 - base_taxa;
  if (rows_after > 0) {
    result.bottomRows(rows_after) =
        logratios_data.bottomRows(rows_after).array().exp();
  }

  // Normalize each column
  result.array().rowwise() /= result.colwise().sum().array();

  assert(result.rows() == logratios_data.rows() + 1);
  assert(result.cols() == logratios_data.cols());

  return result;
}

} // namespace transforms
} // namespace micropraxis
