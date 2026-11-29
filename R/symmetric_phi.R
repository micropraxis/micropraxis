# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Phi_s proportionality measure
#'
#' @param x An object
#'
#' @param cutoffs A numeric vector of finite cutoff values in strictly
#'   increasing order for FDR testing, e.g.
#'   `seq(from = 0.01, to = 1, by = 0.01)`. Repeated or out-of-order values are
#'   rejected. A single cutoff is allowed. Names, if any, are ignored.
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
#'       the order of `cutoffs`, and the numeric columns `cutoff` (the cutoff
#'       value) and `false_discovery_rate` (its estimated false discovery
#'       rate).}
#'     \item{`cutoff`}{The cutoff just before the first one whose false
#'       discovery rate is at least `target_false_discovery_rate`, a single
#'       number taken from `cutoffs`. `NULL` when the first cutoff already
#'       reaches the target, or when no cutoff does.}
#'     \item{`method`}{The name of the proportionality measure,
#'       `"symmetric_phi"`.}
#'   }
#'   The provenance is available with [provenance()].
#'
#' @export
#'
symmetric_phi <- function(
  x,
  cutoffs,
  permutation_count,
  target_false_discovery_rate
) {
  UseMethod("symmetric_phi")
}

#' @rdname symmetric_phi
#' @export
#'
symmetric_phi.default <- function(
  x,
  cutoffs,
  permutation_count,
  target_false_discovery_rate
) {
  stop_dispatch(
    generic = "symmetric_phi",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}


#' @rdname symmetric_phi
#' @export
#'
symmetric_phi.micropraxis_dataset <- function(
  x,
  cutoffs,
  permutation_count,
  target_false_discovery_rate
) {
  validate_dataset(x)
  assert_data_type(x, allowed = "clr", call = "symmetric_phi")

  tmp <- x$counts
  validate_phis_inputs(
    sample_x_feature_clr = tmp,
    permutation_count = permutation_count,
    call = "symmetric_phi"
  )
  validate_phis_cutoffs(cutoffs)

  # Names carry no meaning, so drop them (as.double() does) so they cannot
  # reach the result or provenance. Integer input becomes double so the cutoff
  # column is always double.
  cutoffs <- as.double(cutoffs)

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
        step = "symmetric_phi",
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
      method = "symmetric_phi"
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
    stop_assertion("symmetric_phi requires at least two samples", call = call)
  }

  if (ncol(sample_x_feature_clr) < 2) {
    stop_assertion("symmetric_phi requires at least two features", call = call)
  }
}

# Native counting assumes ordered cutoffs; require distinct thresholds too.
validate_phis_cutoffs <- function(cutoffs) {
  # Checked before the order test: is.unsorted() returns NA for NA input.
  if (
    !is.numeric(cutoffs) ||
      length(cutoffs) == 0 ||
      !all(is.finite(cutoffs))
  ) {
    stop_assertion(
      "cutoffs must be a non-empty numeric vector of finite values",
      call = "symmetric_phi"
    )
  }

  if (is.unsorted(cutoffs, strictly = TRUE)) {
    stop_assertion(
      "cutoffs must be in strictly increasing order",
      call = "symmetric_phi"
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

  first_gte_index <- which(
    result$false_discovery_rates >= target_false_discovery_rate
  )[1]

  # Extract the value directly before it (index - 1)
  # (We include a check to make sure an element actually exists before it)
  if (!is.na(first_gte_index) && first_gte_index > 1) {
    cutoff <- cutoffs[first_gte_index - 1]
  } else {
    # No value exists to the left
    cutoff <- NULL
  }
  result$cutoff <- cutoff

  result$false_discovery_rates <- data.frame(
    cutoff = cutoffs,
    false_discovery_rate = result$false_discovery_rates,
    row.names = NULL
  )

  result
}
