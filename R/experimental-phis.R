# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' @rdname phis
#' @export
#'
phis.micropraxis_dirichlet_community_estimates <- function(
  x,
  cutoffs,
  permutation_count,
  target_false_discovery_rate
) {
  validate_community_estimates(x)
  assert_data_type(x, allowed = "clr", call = "phis")

  sample_x_feature_clr_replicates <- replicates(x)
  validate_phis_replicates(
    sample_x_feature_clr_replicates = sample_x_feature_clr_replicates,
    permutation_count = permutation_count,
    call = "phis"
  )

  result <- sample_x_feature_clr_replicates |>
    estimate_phis(
      cutoffs = cutoffs,
      permutation_count = permutation_count,
      target_false_discovery_rate = target_false_discovery_rate
    )

  new_quantified_proportionality(
    values = result$values,
    variances = result$variances,
    false_discovery_rates = result$false_discovery_rates,
    cutoff = result$cutoff,
    provenance = x |>
      provenance() |>
      append_step(
        step = "phis",
        args = list(
          cutoffs = cutoffs,
          permutation_count = permutation_count,
          target_false_discovery_rate = target_false_discovery_rate
        ),
        call = match.call()
      )
  )
}

#' @rdname phis
#' @export
#'
phis.micropraxis_divnet_community_estimates <- function(
  x,
  cutoffs,
  permutation_count,
  target_false_discovery_rate
) {
  validate_community_estimates(x)
  assert_data_type(x, allowed = "clr", call = "phis")

  tmp <- community_estimate(x)
  sample_x_feature_clr_replicates <- replicates(x)
  validate_phis_inputs(
    sample_x_feature_clr = tmp,
    permutation_count = permutation_count,
    call = "phis"
  )
  validate_phis_replicates(
    sample_x_feature_clr_replicates = sample_x_feature_clr_replicates,
    permutation_count = permutation_count,
    call = "phis"
  )

  main_result <- tmp |>
    estimate_phis_no_replicates(
      cutoffs = cutoffs,
      permutation_count = permutation_count,
      target_false_discovery_rate = target_false_discovery_rate
    )

  variance_result <- sample_x_feature_clr_replicates |>
    # This does the FDR calculation as well as mean, but don't worry about it.
    # 1) There are few replicates with DivNet method, and 2) mean is free if
    # you need variance.
    estimate_phis(
      cutoffs = cutoffs,
      permutation_count = permutation_count,
      target_false_discovery_rate = target_false_discovery_rate
    )

  result <- list(
    values = main_result$values,
    variances = variance_result$variances,
    false_discovery_rates = main_result$false_discovery_rates,
    cutoff = main_result$cutoff
  )

  new_quantified_proportionality(
    values = result$values,
    variances = result$variances,
    false_discovery_rates = result$false_discovery_rates,
    cutoff = result$cutoff,
    provenance = x |>
      provenance() |>
      append_step(
        step = "phis",
        args = list(
          cutoffs = cutoffs,
          permutation_count = permutation_count,
          target_false_discovery_rate = target_false_discovery_rate
        ),
        call = match.call()
      )
  )
}

new_quantified_proportionality <- function(
  values,
  variances,
  false_discovery_rates,
  cutoff,
  provenance
) {
  structure(
    list(
      values = values,
      variances = variances,
      false_discovery_rates = false_discovery_rates,
      cutoff = cutoff,
      method = "phis",
      provenance = provenance
    ),
    class = c(
      "micropraxis_quantified_proportionality",
      "micropraxis_proportionality",
      "micropraxis"
    )
  )
}

#' Test whether an object is a quantified proportionality result.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_quantified_proportionality <- function(x) {
  inherits(x, "micropraxis_quantified_proportionality")
}

# TODO: make sure these checks are documented
validate_phis_replicates <- function(
  sample_x_feature_clr_replicates,
  permutation_count,
  call
) {
  if (length(sample_x_feature_clr_replicates) < 2) {
    stop_assertion("phis requires at least two replicates", call = call)
  }

  validate_phis_inputs(
    sample_x_feature_clr = sample_x_feature_clr_replicates[[1]],
    permutation_count = permutation_count,
    call = call
  )
}

#' Hello Proportionality
#'
#' @return List with keys: `values`, `variances`, `false_discovery_rates`,
#' `cutoff`.
#'
#' @noRd
#'
estimate_phis <- function(
  sample_x_feature_clr_replicates,
  cutoffs,
  permutation_count,
  target_false_discovery_rate
) {
  if (length(sample_x_feature_clr_replicates) <= 1) {
    stop_internal(
      "sample_x_feature_clr_replicates must have more than 1 element"
    )
  }

  validate_phis_cutoff_order(cutoffs)

  result <- glue_estimate_phis(
    sample_x_feature_clr_replicates,
    cutoffs,
    permutation_count
  )
  result$variances[is.nan(result$variances)] <- NA_real_

  rownames(
    result$values
  ) <- colnames(sample_x_feature_clr_replicates[[1]])
  colnames(
    result$values
  ) <- colnames(sample_x_feature_clr_replicates[[1]])

  rownames(
    result$variances
  ) <- colnames(sample_x_feature_clr_replicates[[1]])
  colnames(
    result$variances
  ) <- colnames(sample_x_feature_clr_replicates[[1]])

  names(result$false_discovery_rates) <- cutoffs

  first_gte_index <- which(
    result$false_discovery_rates >= target_false_discovery_rate
  )[1]
  first_gte_value <- result$false_discovery_rates[first_gte_index]

  # Extract the value directly before it (index - 1)
  # (We include a check to make sure an element actually exists before it)
  if (!is.na(first_gte_index) && first_gte_index > 1) {
    value_before <- result$false_discovery_rates[first_gte_index - 1]
    cutoff <- names(value_before) |> as.numeric()
  } else {
    # No value exists to the left
    cutoff <- NULL
  }
  result$cutoff <- cutoff

  result$false_discovery_rates <- data.frame(
    Cutoff = names(cutoffs) |> as.numeric(),
    FalseDiscoveryRate = result$false_discovery_rates,
    row.names = NULL
  )

  result
}
