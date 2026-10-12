// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#pragma once
#include <Eigen/Dense>
#include <micropraxis/error.h>

namespace micropraxis {

namespace data {

namespace detail {

/**
 * Returns a row vector of column means.
 *
 * Each element i of the result is the mean of column i of `m`.
 *
 * Example:
 *   m = {{ 1, 2, 3 },
 *        { 4, 5, 6 }}
 *
 *   column_means(m) => [2.5, 3.5, 4.5]
 *
 * @param m  Input matrix (rows x cols).
 * @returns  Row vector of length cols.
 */
inline Eigen::RowVectorXd column_means(const Eigen::MatrixXd &m) {
  return m.colwise().mean();
}

/**
 * Returns a column vector of row means.
 *
 * Each element i of the result is the mean of row i of `m`.
 *
 * Example:
 *   m = {{ 1, 2, 3 },
 *        { 4, 5, 6 }}
 *
 *   row_means(m) => [2,
 *                    5]
 *
 * @param m  Input matrix (rows x cols).
 * @returns  Column vector of length rows.
 */
inline Eigen::VectorXd row_means(const Eigen::MatrixXd &m) {
  return m.rowwise().mean();
}

/**
 * Centers each column of `m` by subtracting its mean.
 *
 * After centering, each column of the result has mean zero.
 *
 * Example:
 *   m = {{ 1, 2, 3 },
 *        { 4, 5, 6 }}
 *
 *   column_means(m) = [2.5, 3.5, 4.5]
 *
 *   center_columns(m) = {{ -1.5, -1.5, -1.5 },
 *                         {  1.5,  1.5,  1.5 }}
 *
 * @param m  Input matrix (rows x cols).
 * @returns  Matrix of the same shape as `m`.
 */
inline Eigen::MatrixXd center_columns(const Eigen::MatrixXd &m) {
  return m.rowwise() - m.colwise().mean();
}

/**
 * Centers each row of `m` by subtracting its mean.
 *
 * After centering, each row of the result has mean zero.
 *
 * Example:
 *   m = {{ 1, 2, 3 },
 *        { 4, 5, 6 }}
 *
 *   row_means(m) = [2, 5]
 *
 *   center_rows(m) = {{ -1, 0, 1 },
 *                      { -1, 0, 1 }}
 *
 * @param m  Input matrix (rows x cols).
 * @returns  Matrix of the same shape as `m`.
 */
inline Eigen::MatrixXd center_rows(const Eigen::MatrixXd &m) {
  return m.colwise() - m.rowwise().mean();
}

} // namespace detail

// A matrix of integer count data
struct Counts {
public:
  explicit Counts(Eigen::MatrixXd m) : data_(std::move(m)) {}

  Eigen::Index taxa_count() const { return data_.rows(); }
  Eigen::Index sample_count() const { return data_.cols(); }
  const Eigen::MatrixXd &data() const { return data_; }

  /** Returns a copy of the i-th taxon's values across all samples. */
  Eigen::RowVectorXd taxa(Eigen::Index i) const { return data_.row(i); }

  /** Returns a copy of the i-th sample's ALR values across all taxa. */
  Eigen::VectorXd sample(Eigen::Index i) const { return data_.col(i); }

private:
  Eigen::MatrixXd data_;
};

class CenteredCovariates {
  // Only Covariates can construct this.
  friend struct Covariates;

  explicit CenteredCovariates(Eigen::MatrixXd m) : data_(std::move(m)) {}

  Eigen::MatrixXd data_;

public:
  Eigen::Index sample_count() const { return data_.rows(); }
  Eigen::Index variable_count() const { return data_.cols(); }
  const Eigen::MatrixXd &data() const { return data_; }
};

struct Covariates {
public:
  explicit Covariates(Eigen::MatrixXd m) : data_(std::move(m)) {}

  Eigen::Index sample_count() const { return data_.rows(); }
  Eigen::Index variable_count() const { return data_.cols(); }

  /**
   * Returns a covariate matrix centered by variable.
   *
   * That is compute one mean per variable, then subtract each variable's mean
   * from all of that variable's values.  (The variable "owns" the mean.)
   *
   * Makes the variables "centered" ... this could also plausibly be called
   * `center_variables()`.
   */
  inline CenteredCovariates centered_by_variable() const {
    Eigen::MatrixXd result = detail::center_columns(data_);
    assert(result.rows() == data_.rows());
    assert(result.cols() == data_.cols());

    return CenteredCovariates(std::move(result));
  }

private:
  Eigen::MatrixXd data_;
};

// A square covariance matrix.
//
// We use a private memebers here to enforce the square invariant
class CovarianceMatrix {
public:
  // Constructor: takes a matrix, checks that it's square, and stores it.
  // The "explicit" keyword prevents C++ from silently converting a raw
  // Eigen::MatrixXd into a CovarianceMatrix without you asking for it.
  // The ": data_(...)" part initializes the private member
  // directly rather than assigning to it inside the function body (a common
  // C++ thing to do.)
  explicit CovarianceMatrix(Eigen::MatrixXd matrix) : data_(std::move(matrix)) {
    if (data_.rows() != data_.cols()) {
      throw Error("Covariance matrix must be square, but got " +
                  std::to_string(data_.rows()) + "x" +
                  std::to_string(data_.cols()));
    }
  }

  static CovarianceMatrix Zero(const Eigen::Index taxa_count) {
    return CovarianceMatrix(Eigen::MatrixXd::Zero(taxa_count, taxa_count));
  }

  // TODO: the other classes data accessors return copies....ideally these are
  // unified. (No copies...)
  //
  // Read-only access to the underlying matrix. The "&" means we return a
  // reference (like a pointer, but safer) rather than a copy, so this is
  // cheap even for large matrices.  const at the front marks the returned
  // reference as const, while const at the end promises to not modified the
  // implicit 'this' pointer (i.e., the CovarianceMatrix object itself.)
  const Eigen::MatrixXd &data() const { return data_; }

  // Non-const version that lets us modify the underlying data if required.
  // TODO: this is probably not a good idea! Better to provide explicit
  // functions that do what we want to do.
  Eigen::MatrixXd &data() { return data_; }

  Eigen::Index taxa_count() const { return data_.rows(); }

  /**
   * Returns the element-wise reciprocal of the diagonal entries.
   *
   * Equivalent to sigma.diagonal().cwiseInverse(). Used by the "diagonal
   * network" approximation, which treats only the diagonal of the covariance
   * matrix as meaningful.
   *
   * @returns  A vector of length taxa_count(), where each element is
   *           1 / sigma(i, i).
   */
  Eigen::VectorXd reciprocal_diagonal() const {
    Eigen::VectorXd result = data_.diagonal().cwiseInverse();
    assert(result.size() == taxa_count());
    return result;
  }

private:
  // The trailing underscore is a convention for private member variables,
  // to distinguish them from the public getter of the same name above.
  Eigen::MatrixXd data_;
};

// A matrix of ALR-transformed data
class AlrData {
  Eigen::MatrixXd data_;

public:
  // No implicit conversion or copy-initialization
  explicit AlrData(Eigen::MatrixXd m) : data_(std::move(m)) {}

  // Semantic accessors so you don't have to remember rows/cols
  Eigen::Index transformed_taxa_count() const { return data_.rows(); }
  Eigen::Index full_taxa_count() const { return data_.rows() + 1; }
  Eigen::Index sample_count() const { return data_.cols(); }

  const Eigen::MatrixXd &data() const { return data_; }

  /**
   * Mutable reference to the underlying matrix. Used by update_mean.
   *
   * TODO: this is probably not a good idea! See comment above.
   *
   */
  Eigen::MatrixXd &data() { return data_; }

  /** Returns a copy of the i-th taxon's values across all samples. */
  Eigen::RowVectorXd taxa(Eigen::Index i) const { return data_.row(i); }

  /** Returns a copy of the i-th sample's ALR values across all taxa. */
  Eigen::VectorXd sample(Eigen::Index i) const { return data_.col(i); }

  /**
   * Returns a mutable reference to the i-th sample's ALR values across all
   * taxa.
   *
   * @example Here's a silly example:
   *   AlrData alr_data = AlrData(Eigen::MatrixXd::Zero(5, 3));
   *   Eigen::VectorXd v = Eigen::VectorXd::Ones(5);
   *   alr_data.sample(1) = v;
   */
  Eigen::Ref<Eigen::VectorXd> sample(Eigen::Index i) { return data_.col(i); }

  AlrData operator+(const AlrData &other) const {
    if (transformed_taxa_count() != other.transformed_taxa_count() ||
        sample_count() != other.sample_count()) {
      throw Error("AlrData dimensions must match for addition: "
                  "lhs is (" +
                  std::to_string(transformed_taxa_count()) + "x" +
                  std::to_string(sample_count()) +
                  "), "
                  "rhs is (" +
                  std::to_string(other.transformed_taxa_count()) + "x" +
                  std::to_string(other.sample_count()) + ")");
    }
    Eigen::MatrixXd result = data_ + other.data_;
    assert(result.rows() == transformed_taxa_count());
    assert(result.cols() == sample_count());
    return AlrData(std::move(result));
  }

  AlrData operator-(const AlrData &other) const {
    if (transformed_taxa_count() != other.transformed_taxa_count() ||
        sample_count() != other.sample_count()) {
      throw Error("AlrData dimensions must match for subtraction: "
                  "lhs is (" +
                  std::to_string(transformed_taxa_count()) + "x" +
                  std::to_string(sample_count()) +
                  "), "
                  "rhs is (" +
                  std::to_string(other.transformed_taxa_count()) + "x" +
                  std::to_string(other.sample_count()) + ")");
    }
    Eigen::MatrixXd result = data_ - other.data_;
    assert(result.rows() == transformed_taxa_count());
    assert(result.cols() == sample_count());
    return AlrData(std::move(result));
  }

  /**
   * For each taxa, calculate its mean value across all samples.
   *
   * Returns col vector, one entry per taxa.
   */
  Eigen::VectorXd taxa_means() const {
    Eigen::VectorXd result = detail::row_means(data_);
    assert(result.size() == transformed_taxa_count());
    return result;
  }

  AlrData centered_by_taxa() const {
    Eigen::MatrixXd result = detail::center_rows(data_);
    assert(result.rows() == transformed_taxa_count());
    assert(result.cols() == sample_count());
    return AlrData(std::move(result));
  }

  AlrData expected_logratios() const {
    Eigen::MatrixXd result = taxa_means().replicate(1, sample_count());

    assert(result.rows() == taxa_means().size());
    assert(result.cols() == sample_count());

    // Assumption check....
    for (int i = 1; i < sample_count(); ++i) {
      assert(result.col(i - 1) == result.col(i));
    }

    return AlrData(std::move(result));
  }

  /**
   * Computes the covariance matrix between taxa, estimated across samples.
   *
   * Centers each taxon (row) across samples, then computes:
   *   sigma = (centered * centered^T) / (sample_count - 1)
   *
   * The denominator uses (n-1) for an unbiased estimate.
   *
   * @returns
   *   A (transformed_taxa_count x transformed_taxa_count) CovarianceMatrix.
   */
  CovarianceMatrix taxa_covariance() const {
    // taxa x samples, each row mean-centered
    const AlrData centered = centered_by_taxa();
    const Eigen::Index n = sample_count();
    // (taxa x samples) * (samples x taxa) => (taxa x taxa)
    Eigen::MatrixXd sigma = (centered.data() * centered.data().transpose()) /
                            static_cast<double>(n - 1);
    assert(sigma.rows() == transformed_taxa_count());
    assert(sigma.cols() == transformed_taxa_count());
    return CovarianceMatrix(std::move(sigma));
  }
};

class OlsCoefficients {
  // Rows will be variables
  // Cols will be taxa count - 1 (logratio taxa)
  Eigen::MatrixXd data_;
  Eigen::Index sample_count_;

  explicit OlsCoefficients(const Eigen::MatrixXd m,
                           const Eigen::Index sample_count)
      : data_(std::move(m)), sample_count_(sample_count) {}

public:
  // TODO: either ensure these are centered or create a new type that is
  // definitely centered.
  // R code:  b <- OLS(X_c, Y_c)
  // X_c is centered covariates
  // Y_c is centered logratios

  // TODO: these were the solve comments from the old solve function.
  // Solves Ax = b for x (least squares if m != n, "exact" (up to floating point
  // residual errors) if m == n and A is full rank). Uses column-pivoting QR
  // decomposition, which is a good general-purpose choice.
  //
  // To check solution quality after the fact, compute the relative residual:
  //   double relative_error = (A * x - b).norm() / b.norm();
  // This measures how close A*x is to b, normalized to the scale of b.
  // A perfect solution gives 0.0; values below ~1e-10 are excellent; near 1.0
  // means failure. Failure typically indicates A is rank-deficient or nearly
  // singular: consider switching to
  // .bdcSvd(ComputeThinU | ComputeThinV).solve(b) which is more robust in that
  // case.
  //
  /**
   * Yo!
   */
  // TODO: does this ever get used outside of the AlrData context?
  static OlsCoefficients solve(const CenteredCovariates &X_c,
                               const AlrData &centered_alr_data) {
    assert(X_c.sample_count() == centered_alr_data.sample_count());

    // Don't use auto here as we need the actual result, not the Solve template
    // const Eigen::MatrixXd result = X_c.data().colPivHouseholderQr().solve(
    //     centered_alr_data.data().transpose());

    const Eigen::MatrixXd result =
        X_c.data()
            .bdcSvd(Eigen::ComputeThinU | Eigen::ComputeThinV)
            .solve(centered_alr_data.data().transpose());

    assert(result.rows() == X_c.variable_count());
    assert(result.cols() == centered_alr_data.transformed_taxa_count());

    return OlsCoefficients(std::move(result), centered_alr_data.sample_count());
  }

  Eigen::Index transformed_taxa_count() const { return data_.cols(); }
  Eigen::Index full_taxa_count() const { return data_.cols() + 1; }
  Eigen::Index variable_count() const { return data_.rows(); }
  Eigen::Index sample_count() const { return sample_count_; }

  // Access the stored matrix without copying it.
  Eigen::MatrixXd &data() { return data_; }
  const Eigen::MatrixXd &data() const { return data_; }


  // TODO: this function is a bit confusing.
  // Apply coefficients to the covariates (ie centered_covariates %*%
  // ols_coefficients)
  AlrData apply(const CenteredCovariates &X_c) const {
    assert(X_c.variable_count() == variable_count());

    const Eigen::MatrixXd result = (X_c.data() * data_).transpose();

    assert(result.rows() == transformed_taxa_count());
    assert(result.cols() == sample_count());

    return AlrData(std::move(result));
  }
};

/**
 *
 *   b0 <- colMeans(Y_p)
 *   eY <- tcrossprod(rep(1, N), b0)
 *   if (!no_covariates)  {
 *     // NOTE: Y_p gets centered in the OLS function
 *     b <- OLS(X_c, Y_p)
 *     eY <- eY + X_c %*% b
 *   }
 *
 */
// TODO: this should take a CenteredAlrData thingy
inline AlrData expected_logratios(const AlrData &alr,
                                  const CenteredCovariates &X_c) {
  // We first get the expected values without covariate info.
  const AlrData eY_step_1 = alr.expected_logratios();

  // Now we do a solve to get the coefficients.
  const AlrData Y_c = alr.centered_by_taxa();
  const OlsCoefficients b = OlsCoefficients::solve(X_c, Y_c);

  // And then use those coefficients to calculate the expected logratio values
  // b.apply(X_c) computes (X_c * b)^T, giving (taxa x samples)
  return eY_step_1 + b.apply(X_c);
}

} // namespace data

} // namespace micropraxis
