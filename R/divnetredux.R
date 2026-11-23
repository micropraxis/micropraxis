# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

fit_aitchison <- function(
  counts,
  base_taxa_index,
  covariates,
  em_iterations,
  em_burn,
  step_size,
  mc_iterations,
  mc_burn,
  zero_replacement_value
) {
  glue_fit_aitchison(
    counts,
    base_taxa_index - 1,
    covariates,
    em_iterations,
    em_burn,
    step_size,
    mc_iterations,
    mc_burn,
    zero_replacement_value
  )
}

to_composition_matrix <- function(logratios, base_taxa) {
  # We use the C++ one here not because an R version would be slow, but because
  # both R and C++ need this function.
  glue_to_composition_matrix(logratios, base_taxa - 1)
}

generate_counts <- function(
  em_fitted_y,
  em_sigma,
  sample_sums,
  base_taxa_index
) {
  # With two taxa the log-ratio space is one-dimensional, and apply() would
  # simplify its result to a vector, so rebuild the taxa-by-sample shape.
  generated_y <- matrix(
    apply(em_fitted_y, 2, function(taxa) {
      mgcv::rmvn(n = 1, mu = taxa, V = em_sigma)
    }),
    nrow = nrow(em_fitted_y),
    ncol = ncol(em_fitted_y)
  )

  generated_z <- to_composition_matrix(generated_y, base_taxa_index)

  generated_counts <- sapply(
    seq_len(ncol(generated_z)),
    function(sample_index) {
      sample_sum <- sample_sums[sample_index]
      stats::rmultinom(1, size = sample_sum, prob = generated_z[, sample_index])
    }
  )

  generated_counts
}

parametric_bootstrap <- function(
  em_fitted_y,
  em_sigma,
  counts,
  base_taxa_index,
  covariates,
  em_iterations,
  em_burn,
  step_size,
  mc_iterations,
  mc_burn,
  zero_replacement_value
) {
  generated_counts <- generate_counts(
    em_fitted_y = em_fitted_y,
    em_sigma = em_sigma,
    sample_sums = colSums(counts),
    base_taxa_index = base_taxa_index
  )

  fit_aitchison(
    counts = generated_counts,
    base_taxa_index = base_taxa_index,
    covariates = covariates,
    em_iterations = em_iterations,
    em_burn = em_burn,
    step_size = step_size,
    mc_iterations = mc_iterations,
    mc_burn = mc_burn,
    zero_replacement_value = zero_replacement_value
  )
}
