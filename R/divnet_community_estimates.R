# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Generate community estimates using DivNet
#'
#' @description
#' Estimates the true composition of each sample with DivNet (Willis and Martin
#' 2022), and draws parametric bootstrap replicates of those estimates. DivNet
#' models the ALR-transformed counts as multivariate normal, with a mean that
#' depends on the sample covariates, and fits the model with a Monte Carlo
#' Expectation-Maximization algorithm. Samples with the same covariate values
#' share information, so they receive the same estimated composition.
#'
#' The estimates and replicates are inputs to diversity functions such as
#' [shannon()] and [aitchison_distance()], which use the replicates to estimate
#' variances.
#'
#' @param x A micropraxis dataset of counts with at least two samples.
#'
#' @param covariates A one-sided formula specifying the sample covariates, such
#' as `~ BodySite`. Variables are taken from the sample data of `x`.
#'
#' @param base_feature_index The index of the feature to use as the base for
#' the ALR transformation, a whole number between 1 and the number of features.
#' See the "Choosing the base feature" section.
#'
#' @param expectation_maximization_iterations The number of
#' Expectation-Maximization iterations to perform. The first half are
#' discarded as burn-in. Must be an even whole number of at least 2. The
#' original DivNet uses 6 in its "fast" preset and 10 in its "careful" preset.
#'
#' @param monte_carlo_iterations The number of Monte Carlo
#' (Metropolis-Hastings) iterations to perform within each
#' Expectation-Maximization iteration. The first half are discarded as burn-in.
#' Must be an even whole number of at least 2. The original DivNet uses 500 in
#' its "fast" preset and 1000 in its "careful" preset.
#'
#' @param step_size The variance of the Metropolis-Hastings proposals in the
#' Monte Carlo iterations, a single positive finite number. The original DivNet
#' uses 0.01 in both its "fast" and "careful" presets.
#'
#' @param zero_replacement_value The value that replaces each zero count before
#' the ALR transformation, a single positive finite number. Nonzero counts are
#' left unchanged. The original DivNet calls this the perturbation and uses 0.05
#' by default.
#'
#' @param bootstrap_count The number of parametric bootstrap replicates to
#' perform, a whole number of at least 2. The original DivNet uses 5 by
#' default.
#'
#' @return An object of class `c("micropraxis_divnet_community_estimates",
#'   "micropraxis_community_estimates", "micropraxis")` (see
#'   [micropraxis_classes]), a list with these fields:
#'   \describe{
#'     \item{`community_estimate`}{A numeric matrix of the estimated
#'       composition of each sample, with one row per sample and one column per
#'       feature. Row names are the sample IDs and column names the feature
#'       IDs. Each row holds proportions until the estimates are transformed,
#'       for example with [clr()].}
#'     \item{`replicates`}{A list with one matrix per bootstrap replicate, each
#'       with the same shape, dimnames, and data type as `community_estimate`.}
#'     \item{`sample_data`}{The sample data of `x`, a data frame with one row
#'       per sample.}
#'   }
#'   The sample and feature IDs and provenance are available with
#'   [sample_ids()], [feature_ids()], and [provenance()].
#'
#' @section Choosing the tuning settings:
#' The original DivNet R package offers two tuning presets, "fast" (its
#' default) and "careful". In terms of this function's arguments they are:
#'
#' | Argument | "fast" | "careful" |
#' |---|---|---|
#' | `expectation_maximization_iterations` | 6 | 10 |
#' | `monte_carlo_iterations` | 500 | 1000 |
#' | `step_size` | 0.01 | 0.01 |
#'
#' Both presets discard the first half of each set of iterations as burn-in,
#' as this function always does. Outside the presets, the original DivNet
#' defaults to a `zero_replacement_value` of 0.05 and a `bootstrap_count` of 5.
#'
#' More iterations give a more stable fit at the cost of run time, which grows
#' roughly in proportion to the product of the two iteration counts and to
#' `bootstrap_count` plus one, since every bootstrap replicate refits the
#' model. This implementation is fast enough that the "careful" settings are
#' usually practical.
#'
#' @section Choosing the base feature:
#' When no base is given, the original DivNet picks the most abundant feature,
#' by total count, among the features observed in every sample, and fails if no
#' feature is observed in every sample. That is a good default choice here as
#' well. When no feature is observed in every sample, the original DivNet
#' documentation recommends trying several highly abundant features as the base
#' to confirm that the results are robust to the choice.
#'
#' @section Differences from the original DivNet:
#' - Only DivNet's diagonal network is implemented, which uses only the
#'   diagonal of the estimated covariance matrix in the Monte Carlo
#'   iterations. This corresponds to `network = "diagonal"` in the original
#'   DivNet, whose default is instead a generalized inverse of the full
#'   covariance matrix.
#' - Variances come only from the parametric bootstrap. The original DivNet
#'   also offers a nonparametric bootstrap.
#' - `covariates` and `base_feature_index` must be given. The original DivNet
#'   defaults to treating each sample as its own group and to picking the base
#'   feature as described above.
#'
#' @section Validation:
#' DivNet's diversity estimates and their bootstrap variances are described
#' and evaluated in Willis and Martin (2022). The model fit and parametric
#' bootstrap behind this function are tested against the original DivNet
#' implementation, with `network = "diagonal"` and the "fast" preset, on a
#' reference dataset.
#'
#' @references Willis, Amy D., and Bryan D. Martin. 2022. “Estimating Diversity
#' in Networked Ecological Communities.” Biostatistics (Oxford, England) 23 (1):
#' 207–22.
#'
#' @export
#'
divnet_community_estimates <- function(
  x,
  covariates,
  base_feature_index,
  expectation_maximization_iterations,
  monte_carlo_iterations,
  step_size,
  zero_replacement_value,
  bootstrap_count
) {
  UseMethod("divnet_community_estimates")
}

#' @rdname divnet_community_estimates
#' @export
divnet_community_estimates.default <- function(
  x,
  covariates,
  base_feature_index,
  expectation_maximization_iterations,
  monte_carlo_iterations,
  step_size,
  zero_replacement_value,
  bootstrap_count
) {
  stop_dispatch(
    generic = "divnet_community_estimates",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname divnet_community_estimates
#' @export
divnet_community_estimates.micropraxis_dataset <- function(
  x,
  covariates,
  base_feature_index,
  expectation_maximization_iterations,
  monte_carlo_iterations,
  step_size,
  zero_replacement_value,
  bootstrap_count
) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)

  assert_data_type(
    x,
    allowed = "counts",
    call = user_call
  )

  refute_user_replaced_zeros(
    attr(x, "micropraxis_state", exact = TRUE),
    call = user_call
  )

  # DivNet estimates the covariance of the log-ratios across samples, which
  # needs at least two samples. With one, model.matrix() would fail on the
  # covariates with an error that does not say why.
  if (sample_count(x) < 2) {
    stop_argument(
      "divnet_community_estimates requires at least two samples",
      call = user_call
    )
  }

  assert_even_iteration_count(
    expectation_maximization_iterations,
    argument = "expectation_maximization_iterations",
    call = user_call
  )
  assert_even_iteration_count(
    monte_carlo_iterations,
    argument = "monte_carlo_iterations",
    call = user_call
  )

  assert_base_feature_index(
    base_feature_index,
    feature_count(x),
    call = user_call
  )

  # The C++ fit also rejects non-positive values, but its error names the
  # internal arguments, and it never sees NA, TRUE, or a vector, which Rcpp
  # would coerce or truncate to a single double.
  assert_positive_finite_number(
    step_size,
    argument = "step_size",
    call = user_call
  )
  assert_positive_finite_number(
    zero_replacement_value,
    argument = "zero_replacement_value",
    call = user_call
  )

  assert_bootstrap_count(bootstrap_count, call = user_call)

  # The fit requires burn-in to be exactly half of the iterations, so it is
  # derived here rather than exposed as an argument.
  em_burn <- expectation_maximization_iterations %/% 2
  mc_burn <- monte_carlo_iterations %/% 2

  covariate_matrix <- formula_to_covariate_matrix(
    covariates,
    x,
    call = user_call
  )

  counts <- t(x$counts)

  fit_aitchison_result <- fit_aitchison(
    counts = counts,
    covariates = covariate_matrix,
    base_taxa_index = base_feature_index,
    em_iterations = expectation_maximization_iterations,
    em_burn = em_burn,
    step_size = step_size,
    mc_iterations = monte_carlo_iterations,
    mc_burn = mc_burn,
    zero_replacement_value = zero_replacement_value
  )

  bootstrap_result <-
    lapply(
      seq_len(bootstrap_count),
      function(bootstrap_index) {
        message_micropraxis(
          paste0(
            "Bootstrap replicate ",
            bootstrap_index,
            " of ",
            bootstrap_count,
            "\n"
          ),
          call = user_call
        )
        result <- parametric_bootstrap(
          em_fitted_y = fit_aitchison_result$em_fitted_y,
          em_sigma = fit_aitchison_result$sigma_mean,
          counts = counts,
          base_taxa_index = base_feature_index,
          covariates = covariate_matrix,
          em_iterations = expectation_maximization_iterations,
          em_burn = em_burn,
          step_size = step_size,
          mc_iterations = monte_carlo_iterations,
          mc_burn = mc_burn,
          zero_replacement_value = zero_replacement_value
        )

        bootstrap_proportions <- t(result$em_fitted_z)
        rownames(bootstrap_proportions) <- sample_ids(x)
        colnames(bootstrap_proportions) <- feature_ids(x)
        bootstrap_proportions
      }
    )

  provenance <- provenance(x) |>
    append_step(
      step = "divnet_community_estimates",
      arguments = list(
        covariates = covariates,
        base_feature_index = base_feature_index,
        expectation_maximization_iterations = expectation_maximization_iterations,
        monte_carlo_iterations = monte_carlo_iterations,
        step_size = step_size,
        zero_replacement_value = zero_replacement_value,
        bootstrap_count = bootstrap_count
      ),
      call = match.call()
    )

  community_estimate <- t(fit_aitchison_result$em_fitted_z)
  rownames(community_estimate) <- sample_ids(x)
  colnames(community_estimate) <- feature_ids(x)

  new_divnet_community_estimates(
    community_estimate = community_estimate,
    replicates = bootstrap_result,
    data_type = "proportions",
    sample_ids = sample_ids(x),
    feature_ids = feature_ids(x),
    sample_data = x$sample_data,
    provenance = provenance
  )
}

# Burn-in is half of the iterations, so an odd count cannot be split. Checking
# here reports the public argument rather than the internal burn-in value.
assert_even_iteration_count <- function(value, argument, call) {
  if (
    !is.numeric(value) ||
      length(value) != 1 ||
      !is.finite(value) ||
      value < 2 ||
      value %% 2 != 0
  ) {
    stop_argument(
      paste0("`", argument, "` must be an even whole number of at least 2."),
      call = call
    )
  }

  invisible(value)
}

# Variances are estimated from the replicates, and a sample variance needs at
# least two values: with one replicate every variance would be NA.
assert_bootstrap_count <- function(value, call) {
  if (
    !is.numeric(value) ||
      length(value) != 1 ||
      !is.finite(value) ||
      value < 2 ||
      value != floor(value)
  ) {
    stop_argument(
      "`bootstrap_count` must be a whole number of at least 2.",
      call = call
    )
  }

  invisible(value)
}

# Rcpp converts the index to an int, silently truncating a fractional value,
# and the C++ bounds check reports the internal, zero-based base_taxa_index
# rather than the public argument.
assert_base_feature_index <- function(value, feature_count, call) {
  if (
    !is.numeric(value) ||
      length(value) != 1 ||
      !is.finite(value) ||
      value < 1 ||
      value > feature_count ||
      value != floor(value)
  ) {
    stop_argument(
      paste0(
        "`base_feature_index` must be a whole number between 1 and the ",
        "number of features (",
        feature_count,
        ")."
      ),
      call = call
    )
  }

  invisible(value)
}

assert_positive_finite_number <- function(value, argument, call) {
  if (
    !is.numeric(value) ||
      length(value) != 1 ||
      !is.finite(value) ||
      value <= 0
  ) {
    stop_argument(
      paste0("`", argument, "` must be a single positive finite number."),
      call = call
    )
  }

  invisible(value)
}

formula_to_covariate_matrix <- function(covariates, x, call) {
  # DivNet has no response variable, so a two-sided formula has no meaning
  # here.
  if (!inherits(covariates, "formula") || length(covariates) != 2) {
    stop_argument(
      "`covariates` must be a one-sided formula, such as `~ BodySite`.",
      call = call
    )
  }

  # model.matrix() looks up variables missing from the data in the formula's
  # environment, which would silently use an unrelated object that happens to
  # share the name.
  variables <- all.vars(covariates)
  missing_variables <- setdiff(variables, colnames(x$sample_data))
  if (length(missing_variables) > 0) {
    stop_argument(
      paste0(
        "`covariates` uses variables not present in the sample data: ",
        paste(missing_variables, collapse = ", "),
        "."
      ),
      call = call
    )
  }

  # model.matrix() drops rows with NA values, which would leave fewer rows of
  # covariates than there are samples.
  na_columns <- columns_with_na_values(
    x$sample_data[, variables, drop = FALSE]
  )
  if (length(na_columns) > 0) {
    stop_argument(
      paste0(
        "`covariates` uses sample data columns with NA values: ",
        paste(na_columns, collapse = ", "),
        ". Remove or impute these values first."
      ),
      call = call
    )
  }

  mm <- stats::model.matrix(covariates, x$sample_data)

  # A formula such as `~ 0` produces no columns at all.
  if (ncol(mm) == 0) {
    stop_argument(
      "`covariates` specified no covariates.",
      call = call
    )
  }

  # If the user does something like `~ 1` then that's an intercept only model
  # matrix, which is an error. They probably meant to specify a model in which
  # every sample is "unique" or in it's own group. So maybe want to warn them.
  if (ncol(mm) == 1 && colnames(mm)[[1]] == "(Intercept)") {
    stop_argument(
      "`covariates` specified an intercept only model. Did you mean to specify a covariate?",
      call = call
    )
  }

  # If there is no intercept column, then the user probably tried to use the `-
  # 1`, which produces a one-hot encoding for categorial/factor variables. This
  # is not what we want. We want the "treatment encoding". So, rather than drop
  # the first column assuming it's part of a one hot factor encoding, we throw.
  # Like, the user could have specified `~ a + b - 1`, and if b is a factor then
  # the columns will be a, then all levels of b, so it would be tricky to
  # reliably remove the first column of the one-hot encoding.
  if (!("(Intercept)" %in% colnames(mm))) {
    stop_argument(
      "`covariates` specified no intercept column. Did you add a `- 1` to remove it? That will do one-hot encoding for factors, but we want treatment encoding.",
      call = call
    )
  }

  # Depending on the way the user specified the formula, there may or not be an
  # intercept column. If there is, we want to drop it.
  if (colnames(mm)[[1]] == "(Intercept)") {
    mm <- mm[, -1, drop = FALSE]
  }

  mm
}
