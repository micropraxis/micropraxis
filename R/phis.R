# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Generate a named vector of cutoffs
#'
#' Proportionality methods like `phis` determine the FDR rate at various
#' cutoffs. This function can be used to build the `cutoffs` argument to those
#' functions.
#'
#' A decent starting point for `phis` is
#' `cutoffs(from = 0.01, to = 1, by = 0.01)`.
#'
#' @param from The starting value of the sequence
#' @param to The ending value of the sequence
#' @param by The step size of the sequence
#'
#' @return A named vector of cutoffs
#'
#' @examples
#' cutoffs(from = 0.01, to = 1, by = 0.01)
#'
#' @export
#'
cutoffs <- function(from, to, by) {
  result <- seq(from = from, to = to, by = by)
  names(result) <- result
  result
}

#' Phi_s proportionality measure
#'
#' @param x An object
#'
#' @param cutoffs A named vector of cutoff values in strictly increasing order
#'   for FDR testing. Repeated or out-of-order values are rejected. A single
#'   cutoff is allowed. (You can use the `cutoffs()` function to generate
#'   these.)
#'
#' @param permutation_count The number of permutations for FDR testing (e.g.,
#' 100). Must be a whole number of at least 1. For replicate estimates, null
#' distributions are pooled across `replicate_count * permutation_count`
#' permuted matrices.
#'
#' @param target_false_discovery_rate The target false discovery rate (e.g.,
#' 0.05)
#'
#' @details
#' At least two samples and two features are required. For estimate types with
#' replicates, at least two replicates are required.
#'
#' Degenerate pairs, including constant or exactly/near anti-correlated
#' features, are returned as `Inf` and are never counted as discoveries. On the
#' replicate path, a pair is degenerate if any replicate is degenerate, and its
#' variance is returned as `NA` because it is undefined. DivNet values come from
#' the point estimate while variances come from replicates, so they can differ.
#'
#' @export
#'
phis <- function(x, cutoffs, permutation_count, target_false_discovery_rate) {
  UseMethod("phis")
}

#' @rdname phis
#' @export
#'
phis.default <- function(
  x,
  cutoffs,
  permutation_count,
  target_false_discovery_rate
) {
  stop_dispatch(
    generic = "phis",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}


#' @rdname phis
#' @export
#'
phis.micropraxis_mpd <- function(
  x,
  cutoffs,
  permutation_count,
  target_false_discovery_rate
) {
  validate_mpd(x)
  assert_data_type(x, allowed = "clr", call = "phis")

  tmp <- counts(x)
  validate_phis_inputs(
    sample_x_feature_clr = tmp,
    permutation_count = permutation_count,
    call = "phis"
  )

  main_result <- tmp |>
    estimate_phis_no_replicates(
      cutoffs = cutoffs,
      permutation_count = permutation_count,
      target_false_discovery_rate = target_false_discovery_rate
    )

  result <- list(
    values = main_result$values,
    false_discovery_rates = main_result$false_discovery_rates,
    cutoff = main_result$cutoff
  )

  new_proportionality(
    values = result$values,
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

new_proportionality <- function(
  values,
  false_discovery_rates,
  cutoff,
  provenance
) {
  structure(
    list(
      values = values,
      false_discovery_rates = false_discovery_rates,
      cutoff = cutoff,
      method = "phis",
      provenance = provenance
    ),
    class = c(
      "micropraxis_proportionality",
      "micropraxis"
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

#' Test whether an object is a proportionality result.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_proportionality <- function(x) {
  inherits(x, "micropraxis_proportionality")
}

#' Test whether an object is a quantified proportionality result.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_quantified_proportionality <- function(x) {
  inherits(x, "micropraxis_quantified_proportionality")
}

# TODO: update the print method

#' Printing phis classes
#'
#' @param x an object
#' @param ... further arguments passed to or from other methods
#'
#' @export
print.micropraxis_phis_proportionality <- function(x, ...) {
  cat(
    paste0("A micropraxis_phis_proportionality object"),
    paste0("- method: ", x$method),
    paste0("- values: a ", nrow(x$values), " x ", ncol(x$values), " matrix"),
    paste0(
      "- variances: a ",
      nrow(x$variances),
      " x ",
      ncol(x$variances),
      " matrix"
    ),
    sep = "\n"
  )

  invisible(x)
}


# TODO: make sure these checks are documented.
validate_phis_inputs <- function(
  sample_x_feature_clr,
  permutation_count,
  call
) {
  # Should clean up this check a bit.... could be a number >= 0 type check.
  if (
    !is.numeric(permutation_count) ||
      is.complex(permutation_count) ||
      length(permutation_count) != 1 ||
      is.na(permutation_count) ||
      !is.finite(permutation_count) ||
      permutation_count < 1 ||
      permutation_count != floor(permutation_count)
  ) {
    stop_assertion(
      "permutation_count must be a whole number of at least 1",
      call = call
    )
  }

  if (!is.matrix(sample_x_feature_clr)) {
    stop_assertion("the CLR data must be a matrix", call = call)
  }

  if (nrow(sample_x_feature_clr) < 2) {
    stop_assertion("phis requires at least two samples", call = call)
  }

  if (ncol(sample_x_feature_clr) < 2) {
    stop_assertion("phis requires at least two features", call = call)
  }
}

# Native counting assumes ordered cutoffs; require distinct thresholds too.
validate_phis_cutoff_order <- function(cutoffs) {
  if (is.unsorted(cutoffs, strictly = TRUE)) {
    stop_assertion(
      "cutoffs must be in strictly increasing order",
      call = "phis"
    )
  }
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

#' Hello Proportionality
#'
#' @return List with keys: `values`, `false_discovery_rates`, `cutoff`.
#'
#' @noRd
#'
estimate_phis_no_replicates <- function(
  sample_x_feature_clr,
  cutoffs,
  permutation_count,
  target_false_discovery_rate
) {
  if (is.null(names(cutoffs))) {
    stop_internal("cutoffs must have names")
  }

  validate_phis_cutoff_order(cutoffs)

  result <- glue_estimate_phis_no_replicates(
    sample_x_feature_clr,
    cutoffs,
    permutation_count
  )

  rownames(
    result$values
  ) <- colnames(sample_x_feature_clr)
  colnames(
    result$values
  ) <- colnames(sample_x_feature_clr)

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
