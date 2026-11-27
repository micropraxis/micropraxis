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
#' 100). Must be a whole number of at least 1.
#'
#' @param target_false_discovery_rate The target false discovery rate (e.g.,
#' 0.05)
#'
#' @details
#' At least two samples and two features are required.
#'
#' Degenerate pairs, including constant or exactly/near anti-correlated
#' features, are returned as `Inf` and are never counted as discoveries.
#'
#' @return A `micropraxis_proportionality` object (see [micropraxis_classes]),
#'   a list with these fields:
#'   \describe{
#'     \item{`values`}{A numeric matrix of the phi_s value of each pair of
#'       features, with one row and one column per feature and the feature IDs
#'       as row and column names.}
#'     \item{`false_discovery_rates`}{A data frame with one row per cutoff, in
#'       the order of `cutoffs`, and the numeric columns `Cutoff` (read from
#'       the names of `cutoffs`) and `FalseDiscoveryRate` (its estimated false
#'       discovery rate).}
#'     \item{`cutoff`}{The cutoff just before the first one whose false
#'       discovery rate is at least `target_false_discovery_rate`, a single
#'       number read from the names of `cutoffs`. `NULL` when the first cutoff
#'       already reaches the target, or when no cutoff does.}
#'     \item{`method`}{The name of the proportionality measure, `"phis"`.}
#'   }
#'   The provenance is available with [provenance()].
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
phis.micropraxis_dataset <- function(
  x,
  cutoffs,
  permutation_count,
  target_false_discovery_rate
) {
  validate_dataset(x)
  assert_data_type(x, allowed = "clr", call = "phis")

  tmp <- x$counts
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
        arguments = list(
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
  new_micropraxis_object(
    list(
      values = values,
      false_discovery_rates = false_discovery_rates,
      cutoff = cutoff,
      method = "phis"
    ),
    class = "micropraxis_proportionality",
    attributes = list(micropraxis_provenance = provenance)
  )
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
