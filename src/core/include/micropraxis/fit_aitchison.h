// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

#include "micropraxis/data.h"
#include "micropraxis/error.h"
#include "micropraxis/transforms.h"
#include <Eigen/Dense>
#include <vector>

// Non-template functions defined in a header must be marked inline to satisfy
// the One Definition Rule (ODR) when this header is included in multiple
// translation units. This is a linkage directive, not an optimization hint.

namespace micropraxis {

namespace fit_aitchison {

namespace detail {

/**
 * Updates a running mean in-place using Welford's online algorithm:
 *
 *   mean_n = mean_{n-1} + (x_n - mean_{n-1}) / n
 *
 * @param mean_n_minus_1
 *     The current running mean, computed over `prior_count` items.
 *     Updated in-place to become mean_n.
 * @param x_n
 *     The new item to incorporate.
 * @param prior_count
 *     The number of items already incorporated into `mean_n_minus_1`.
 *     See examples below for the two common patterns.
 *
 * Example 1 -- seed with the first item, iterate over the rest:
 *
 *   // 1 item is already in the mean
 *   Eigen::MatrixXd mean = items[0];
 *   for (int i = 1; i < items.size(); ++i) {
 *     // prior_count matches i: was 1 before loop, grows with each step
 *     update_mean(mean, items[i], i);
 *   }
 *
 * Example 2 -- seed with zeros, iterate over all items (e.g. EM accumulation):
 *
 *   // 0 items are in the mean
 *   Eigen::MatrixXd mean = Eigen::MatrixXd::Zero(rows, cols);
 *   for (int i = 0; i < items.size(); ++i) {
 *     // prior_count matches i: was 0 before loop, grows with each step
 *     update_mean(mean, items[i], i);
 *   }
 */
inline void update_mean(Eigen::MatrixXd &mean_n_minus_1,
                        const Eigen::MatrixXd &x_n, const long prior_count) {
  assert(mean_n_minus_1.rows() == x_n.rows());
  assert(mean_n_minus_1.cols() == x_n.cols());

  // n is the total item count after adding in the new value.
  const double n = static_cast<double>(prior_count + 1);

  // This will now be mean_n
  mean_n_minus_1.array() += (x_n.array() - mean_n_minus_1.array()) / n;
}

inline void update_mean(data::CovarianceMatrix &mean_n_minus_1,
                        const data::CovarianceMatrix &x_n,
                        const long prior_count) {
  assert(mean_n_minus_1.taxa_count() == x_n.taxa_count());
  update_mean(mean_n_minus_1.data(), x_n.data(), prior_count);
}

inline void update_mean(data::OlsCoefficients &mean_n_minus_1,
                        const data::OlsCoefficients &x_n,
                        const long prior_count) {
  assert(mean_n_minus_1.variable_count() == x_n.variable_count());
  assert(mean_n_minus_1.transformed_taxa_count() ==
         x_n.transformed_taxa_count());

  // This needs to be in a tmp for it to work....
  Eigen::MatrixXd tmp = mean_n_minus_1.data();
  update_mean(tmp, x_n.data(), prior_count);
}

/**
 * Returns a copy of `v` with the element at `index` removed.
 *
 * Example:
 *   v = [10, 20, 30, 40]
 *
 *   remove_at(v, 0) = [20, 30, 40]
 *   remove_at(v, 1) = [10, 30, 40]
 *   remove_at(v, 3) = [10, 20, 30]
 *
 * @param v
 *   Input vector of size n.
 * @param
 *   index Zero-based index of the element to remove. Must satisfy
 *    0 <= index < v.size().
 * @returns
 *   Vector of size n - 1.
 */
inline Eigen::VectorXd remove_at(const Eigen::VectorXd &v,
                                 const Eigen::Index index) {

  // Assert index is in bounds
  assert(index >= 0 && index < v.size());

  Eigen::VectorXd new_v(v.size() - 1);

  for (Eigen::Index i = 0, j = 0; i < v.size(); i++) {
    if (i != index) {
      new_v[j++] = v[i];
    }
  }

  return new_v;
}

/**
 * Offset Yi by draws from a random distribution, e.g., add a bit of noise.
 *
 * Modifies Yi_star in-place.
 */
template <typename RngNormal>
void set_Yi_star(const Eigen::VectorXd &Yi, Eigen::VectorXd &Yi_star,
                 const double sd, const RngNormal &rng) {
  for (int i = 0; i < Yi.size(); ++i) {
    Yi_star(i) = Yi(i) + rng(0.0, sd);
  }
}

// Eq5pt1 <- sum(Wi) * (log(sum(exp(Yi)) + 1) - log(sum(exp(Yi.star)) + 1))
inline double do_Eq5pt1(const Eigen::VectorXd &Yi,
                        const Eigen::VectorXd &Yi_star,
                        const Eigen::VectorXd &Wi) {
  // .array switches to coefficient-wise mode rather than linear-algebra mode.
  // This let's you do the element-wise operations.
  const double Yi_exp_sum = Yi.array().exp().sum();
  const double Yi_star_exp_sum = Yi_star.array().exp().sum();

  return Wi.sum() *
         (std::log(Yi_exp_sum + 1.0) - std::log(Yi_star_exp_sum + 1.0));
}

// Eq5pt2 <- sum(Wi[-base] * (Yi.star - Yi))
inline double do_Eq5pt2(const Eigen::VectorXd &Yi,
                        const Eigen::VectorXd &Yi_star,
                        const Eigen::VectorXd &Wi_no_base_taxa) {
  assert(Yi.size() == Yi_star.size());
  assert(Yi.size() == Wi_no_base_taxa.size());

  // If you look at the Rust code there is a weighted sum of differences that is
  // basically this. But with Eigen we can simplify it.
  return Wi_no_base_taxa.dot(Yi_star - Yi);
}

// (orig DivNet)
//   Eq5pt3 <- -0.5 * crossprod((Yi.star - eYi), sigInv) %*% (Yi.star - eYi)
// (Rust)
//   do_Eq5pt3: -0.5 * (Yi_star - eYi)^T * diag(sigInv_vec) * (Yi_star - eYi)
// (diagonal matrix case, so this reduces to element-wise multiply then sum)
// IMPORTANT: this only works in the diagonal network case.
inline double do_Eq5pt3(const Eigen::VectorXd &Yi_star,
                        const Eigen::VectorXd &eYi,
                        const Eigen::VectorXd &sigInv_vec) {
  assert(Yi_star.size() == eYi.size());
  const Eigen::VectorXd diff = Yi_star - eYi;
  assert(diff.size() == sigInv_vec.size());

  // diff^2 .* sigInv_vec, then sum
  // again, we use the .array to do element-wise operations here
  return -0.5 * (diff.array().square() * sigInv_vec.array()).sum();
}

// (orig DivNet)
//   Eq5pt4 <- -0.5 * crossprod((Yi - eYi), sigInv) %*% (Yi - eYi)
// (Rust)
//   do_Eq5pt4: -0.5 * (Yi - eYi)^T * diag(sigInv_vec) * (Yi - eYi)
// NOTE: same as Eq5pt3 but with different inputs. Could simplify this.
inline double do_Eq5pt4(const Eigen::VectorXd &Yi, const Eigen::VectorXd &eYi,
                        const Eigen::VectorXd &sigInv_vec) {
  assert(Yi.size() == eYi.size());
  const Eigen::VectorXd diff = Yi - eYi;
  assert(diff.size() == sigInv_vec.size());

  return -0.5 * (diff.array().square() * sigInv_vec.array()).sum();
}

template <typename RngUniform>
bool is_accepted(const double Eq5pt1, const double Eq5pt2, const double Eq5pt3,
                 const double Eq5pt4, const RngUniform &rng) {
  const double full_rat = Eq5pt1 + Eq5pt2 + Eq5pt3 - Eq5pt4;
  return rng(0.0, 1.0) < std::min(std::exp(full_rat), 1.0);
}

} // namespace detail

struct FitAitchisonResult {
  // b0
  Eigen::VectorXd logratios_taxa_means;

  // beta from old code (or gamma from paper)
  data::OlsCoefficients coefficients;

  // fitted y
  data::AlrData logratios;

  // fitted z
  Eigen::MatrixXd proportions;

  // sigma
  data::CovarianceMatrix covariance;
};

/** Fit Aitchison
 *
 * @param counts count matrix (W) (rows = taxa, cols = samples)
 * @param covariates Covariates (X) (rows = samples, cols = variables)
 *
 */
template <typename RngNormal, typename RngUniform, typename Logger>
FitAitchisonResult
fit_aitchison(const data::Counts &counts, const Eigen::Index base_taxa_index,
              const data::Covariates &covariates, const int em_iterations,
              const int em_burn, const double step_size,
              const int mc_iterations, const int mc_burn,
              const double zero_replacement_value, const RngNormal &rng_normal,
              const RngUniform &rng_uniform, const Logger &logger) {
  logger("Starting fit_aitchison...\n");

  if (base_taxa_index < 0 || base_taxa_index >= counts.taxa_count()) {
    throw Error("base_taxa_index out of bounds");
  }

  if (counts.sample_count() != covariates.sample_count()) {
    throw Error(
        "sample count in `counts` doesn't match sample count in `covariates`");
  }

  if (em_burn * 2 != em_iterations) {
    throw Error("EM Iterations must be twice EM Burn");
  }

  if (mc_burn * 2 != mc_iterations) {
    throw Error("MC Iterations must be twice MC Burn");
  }

  if (em_iterations <= 0 || em_burn <= 0 || mc_iterations <= 0 ||
      mc_burn <= 0 || step_size <= 0 || zero_replacement_value <= 0) {
    throw Error("em_iterations, em_burn, mc_iterations, mc_burn, step_size, "
                "and zero_replacement_value must be greater than zero");
  }

  // this is called Y in the original code
  data::AlrData logratios =
      transforms::alr(counts, base_taxa_index, zero_replacement_value);

  // TODO: need to do assertions on these values, either here or in the caller.
  Eigen::Index sample_count = logratios.sample_count();
  Eigen::Index taxa_count = logratios.full_taxa_count();

  // Aka b0
  Eigen::VectorXd logratios_taxa_means = logratios.taxa_means();
  // eY <- tcrossprod(rep(1, N), b0) -- N is samples, b0 is lr taxa means
  // in R this will give rows=samples, cols=taxa, where each col/taxa takes the
  // value of its mean
  // data::AlrData expected_logratios = logratios.expected_logratios();

  // Needed for OLS solving

  // data::AlrData centered_logratios = logratios.centered_by_taxa();
  // Center columns (subtract each variable's mean across samples):
  // col_means is a row vector (one per column/variable)
  data::CenteredCovariates centered_covariates =
      covariates.centered_by_variable();

  // R code:  b <- OLS(X_c, Y_c)
  // X_c is centered covariates
  // Y_c is centered logratios

  // b
  // auto ols_coefficients =
  //     data::OlsCoefficients::solve(centered_covariates, centered_logratios);

  // R code:  eY <- eY + X_c %*% b
  // This is eY in the Rust code
  // Note: this is slightly confusing because the method centers the logratios
  //
  // sigma is the taxa covariance matrix
  // (logratios - expected_logrations) are essentially the residuals
  //
  data::AlrData expected_logratios =
      data::expected_logratios(logratios, centered_covariates);
  data::CovarianceMatrix sigma =
      (logratios - expected_logratios).taxa_covariance();

  data::CovarianceMatrix sigma_mean =
      data::CovarianceMatrix::Zero(sigma.taxa_count());

  // These are all the b0 values calculated from the EM
  // Taxa will be large, EM will be small. So we will store it this way so that
  // column means will be fast.
  Eigen::MatrixXd all_em_logratios_taxa_means =
      Eigen::MatrixXd::Zero(taxa_count - 1, em_iterations - em_burn);

  // b is coefficients I believe, better name
  // We do it like this so we can push_back with std::move to move the data into
  // this vector.
  std::vector<data::OlsCoefficients> all_em_b =
      std::vector<data::OlsCoefficients>();
  all_em_b.reserve(em_iterations - em_burn);

  // Expectation Maximization
  for (int em_index = 0; em_index < em_iterations; ++em_index) {
    std::string msg = "EM iteration " + std::to_string(em_index) + " of " +
                      std::to_string(em_iterations) + "\n";
    logger(msg);

    // Y is logrations, i is this one, MH: Metropolis-Hastings
    //
    // Anyway, it's a leftover name from the old code. Please change!
    //
    // Size is taxa_count - 1 x sample_count, init with zeros
    Eigen::MatrixXd Yi_MH = Eigen::MatrixXd::Zero(taxa_count - 1, sample_count);

    // DivNet's "diagonal network" uses only the diagonal entries of the sigma
    // matrix. By doing this we can do vector math instead of matrix math later
    // to speed things up.
    Eigen::VectorXd sigma_inverse = sigma.reciprocal_diagonal();

    // This holds one logratio matrix per monte carlo iteration.
    //
    // size of vector is MC_ITER - MC_BURN
    std::vector<data::AlrData> mc_iter_logratios;
    mc_iter_logratios.reserve(mc_iterations - mc_burn);
    // Set everything to zero matrices for now.
    for (int i = 0; i < mc_iterations - mc_burn; ++i) {
      // Use empace_back to forward this arg directly to the AlrData
      // constructor, even though it's constructor is marked explicit...this is
      // fine.
      mc_iter_logratios.emplace_back(
          Eigen::MatrixXd::Zero(taxa_count - 1, sample_count));
    }

    // This loop is the core of mcmat function from rust
    for (int sample_index = 0; sample_index < sample_count; ++sample_index) {
      // SIGNPOST_SCOPE("SAMPLE ITER!");

      // Probably these assertions could be somewhere else.
      assert(mc_iterations > 0);
      assert(mc_burn > 0);
      assert(em_iterations > 0);
      assert(em_burn > 0);
      // Putting them always at double let's us do a little hack to halve the
      // memory.
      assert(mc_iterations == mc_burn * 2);
      assert(em_iterations == em_burn * 2);

      // Yeah the 'i' is the sample index from the paper. In our code, that
      // would be called 'sample_index'... Yi ... that's the logratios for taxa
      // for this sample.
      Eigen::VectorXd Yi = logratios.sample(sample_index);
      Eigen::VectorXd Yi_star = Eigen::VectorXd::Zero(Yi.size());
      Eigen::VectorXd Yi_mean = Eigen::VectorXd::Zero(taxa_count - 1);

      // Wi ... these are counts for this sample
      Eigen::VectorXd Wi = counts.sample(sample_index);
      Eigen::VectorXd Wi_no_base_taxa = detail::remove_at(Wi, base_taxa_index);

      // NOTE: this was originally where I init the mc_iter_logratios

      // Now that we have some set up, we can run through the monte carlo
      // iterations.
      for (int actual_mci = 0; actual_mci < mc_iterations; ++actual_mci) {
        bool in_mc_burn = actual_mci < mc_burn;

        int effective_mci;
        if (in_mc_burn) {
          effective_mci = actual_mci;
        } else {
          effective_mci = actual_mci - mc_burn;
        }

        const Eigen::VectorXd eYi = expected_logratios.sample(sample_index);

        detail::set_Yi_star(Yi, Yi_star, step_size, rng_normal);

        // My old Rust code and the original DivNet code have 5.x style names.
        // These were both written before the paper. It would be nice to
        // harmonize them with the paper!

        const double eq_5_1 = detail::do_Eq5pt1(Yi, Yi_star, Wi);
        const double eq_5_2 = detail::do_Eq5pt2(Yi, Yi_star, Wi_no_base_taxa);
        const double eq_5_3 = detail::do_Eq5pt3(Yi_star, eYi, sigma_inverse);
        const double eq_5_4 = detail::do_Eq5pt4(Yi, eYi, sigma_inverse);

        const bool accepted =
            detail::is_accepted(eq_5_1, eq_5_2, eq_5_3, eq_5_4, rng_uniform);

        if (accepted) {
          // Yi are the logratios for this sample. In this case we accepted so
          // we replace them with the Yi_star ones.
          Yi = Yi_star;
        }

        if (!in_mc_burn) {
          // Yi are the new logratios for this sample. Since we aren't in the mc
          // burn, then we update it.
          mc_iter_logratios[effective_mci].sample(sample_index) = Yi;
        }

        // We also need to update the Yi_mean, but only if we're passed the burn
        // stage. And also, the first non-burn iteration will be different.
        if (actual_mci == mc_burn) {
          // This is the first non-burn iteration of the monte carlo process.
          // Mean will be current value of the tracker.
          Yi_mean = Yi;
        } else if (actual_mci > mc_burn) {
          // We need to update the running mean.
          // See the update_mean function in the Rust code (fit_aitchison.rs)
          //
          Yi_mean =
              Yi_mean + (Yi - Yi_mean) / static_cast<double>(effective_mci + 1);
        }
      } // End MC loop

      // Now we're done with MC iterations, so we need to set the Yi_MH thing
      // for this sample.
      Yi_MH.col(sample_index) = Yi_mean;
    } // End Sample Loop

    // Now here, in the Rust code, there is Y_new = mcmat(...).  We
    // have Yi_MH instead of Y_new here. Probably we should rename it
    // to something more meaningful.

    // This basically invalidates Yi_MH
    data::AlrData Y_MH = data::AlrData(std::move(Yi_MH));

    // Recall that this is b0
    logratios_taxa_means = Y_MH.taxa_means();

    // update sigma ... now the thing is....the sigma we use for the MC
    // iterations is just the diagonal, so we can probably do that here too.
    {
      size_t mc_kept = mc_iterations - mc_burn;

      Eigen::MatrixXd updated_sigma_buffer =
          Eigen::MatrixXd::Zero(taxa_count - 1, taxa_count - 1);

      for (size_t mci = 0; mci < mc_kept; ++mci) {
        // Pretty sure the noalias isn't required with subtraction
        assert(mc_iter_logratios[mci].transformed_taxa_count() ==
               expected_logratios.transformed_taxa_count());
        assert(mc_iter_logratios[mci].sample_count() ==
               expected_logratios.sample_count());
        // Consider moving the allocation out of the MC iterations
        auto diff = mc_iter_logratios[mci] - expected_logratios;

        // Accumulate 1 * diff * diff^T into upper triangle
        updated_sigma_buffer.selfadjointView<Eigen::Upper>().rankUpdate(
            diff.data(), 1.0);
      }

      // Now updated_sigma_buf holds sum over MC iters of (diff * diff^T /
      // nsamples) Divide by sample_count * mc_kept to get the grand mean.
      //
      // Check the notes for why we don't divide out the sample_count during the
      // iterations.
      updated_sigma_buffer /= static_cast<double>(sample_count * mc_kept);

      // Symmetrize (copy upper triangle to lower)
      data::CovarianceMatrix tmp = data::CovarianceMatrix(
          updated_sigma_buffer.selfadjointView<Eigen::Upper>());

      // and write back to sigma so we have the updated version
      sigma = tmp;
    }

    // get b
    // get_b(centered_covariates, Y_new.center_by_col())
    // Y_new for us is Y_MH
    data::AlrData centered_logratios = Y_MH.centered_by_taxa();
    data::OlsCoefficients b =
        data::OlsCoefficients::solve(centered_covariates, centered_logratios);

    // b0 + X_c * b, assembled directly (not via data::expected_logratios which
    // adds b internally)
    {
      Eigen::MatrixXd tmp =
          b.apply(centered_covariates).data().colwise() + logratios_taxa_means;
      expected_logratios = data::AlrData(std::move(tmp));
    }

    // TODO: original code tracks the b0 for each EM step too. Should we?

    // and if we're passed the EM burn period, we need to update sigma mean, and
    // other stuff.
    if (em_index >= em_burn) {
      int effective_em_index = em_index - em_burn;
      detail::update_mean(sigma_mean, sigma, effective_em_index);

      all_em_logratios_taxa_means.col(effective_em_index) =
          logratios_taxa_means;

      all_em_b.push_back(std::move(b));
    }
  } // End EM loop

  // This is beta0
  assert(all_em_logratios_taxa_means.rows() == taxa_count - 1);
  assert(all_em_logratios_taxa_means.cols() == em_iterations - em_burn);
  Eigen::VectorXd em_logratios_taxa_means =
      data::detail::row_means(all_em_logratios_taxa_means);
  assert(em_logratios_taxa_means.size() == taxa_count - 1);

  data::OlsCoefficients em_beta = all_em_b[0];
  for (size_t i = 1; i < all_em_b.size(); ++i) {
    detail::update_mean(em_beta, all_em_b[i], i);
  }

  // Add beta0[taxa_index] to every element in row taxa_index
  // basically broadcasting beta0 across columns.
  // or, add same vector to every column, that is broadcasting over the row
  // axis.
  //
  // TODO: this should really be in a testable function.
  Eigen::MatrixXd tmp = em_beta.apply(centered_covariates).data().colwise() +
                        em_logratios_taxa_means;
  data::AlrData em_fitted_y = data::AlrData(std::move(tmp));

  Eigen::MatrixXd em_fitted_z =
      transforms::to_composition_matrix(em_fitted_y, base_taxa_index);

  return FitAitchisonResult{std::move(em_logratios_taxa_means),
                            std::move(em_beta), std::move(em_fitted_y),
                            std::move(em_fitted_z), std::move(sigma_mean)};
}

} // namespace fit_aitchison
} // namespace micropraxis
