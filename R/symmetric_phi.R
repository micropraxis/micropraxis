# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Symmetric phi proportionality
#'
#' Measures how proportional each pair of features is across samples, with the
#' symmetric phi (phi_s) statistic, and estimates a false discovery rate for a
#' range of cutoffs by permutation. For the CLR values `x` and `y` of two
#' features:
#'
#' `phi_s = var(x - y) / var(x + y)`
#'
#' It is 0 when the two features are perfectly proportional, and smaller values
#' mean more proportional. Unlike phi, it gives the same value whichever feature
#' of the pair comes first.
#'
#' @param x A CLR-transformed dataset, as made by [clr()].
#'
#' @param cutoffs A numeric vector of finite cutoff values in strictly
#'   increasing order for FDR testing, e.g.
#'   `seq(from = 0.01, to = 1, by = 0.01)`. Repeated or out-of-order values are
#'   rejected. A single cutoff is allowed, but it is both the first and the
#'   last cutoff, so the chosen `cutoff` always comes with a warning (see the
#'   return value). Names, if any, are ignored.
#'
#' @param permutation_count The number of permutations for FDR testing (e.g.,
#' 100). Must be a whole number of at least 1.
#'
#' @param target_false_discovery_rate The target false discovery rate (e.g.,
#' 0.05). Must be a single number greater than 0 and at most 1.
#'
#' @details
#' At least two samples and two features are required.
#'
#' Degenerate pairs, including constant or exactly/near anti-correlated
#' features, are returned as `Inf` and are never counted as discoveries.
#'
#' A pair counts as a discovery at a cutoff when its phi_s value is strictly
#' less than the cutoff, so the discoveries at the chosen `cutoff` are the pairs
#' with `values < cutoff`.
#'
#' The chosen `cutoff` is conservative, that is, it and every cutoff before it
#' have a false discovery rate below `target_false_discovery_rate`, even if some
#' later cutoff dips back below the target. A false discovery rate equal to the
#' target counts as reaching it.
#'
#' The false discovery rate at each cutoff is estimated from
#' `permutation_count` permutations. Each permutation shuffles every sample's
#' CLR values across its features, which breaks any proportionality between
#' features, and counts the pairs with phi_s below the cutoff. The mean count
#' over the permutations, divided by the number of discoveries in the real
#' data, is the estimate. Permutations use R's random number generator, so set
#' a seed with [set.seed()] for reproducible false discovery rates.
#'
#' @section Validation:
#' Lovell et al. (2015) introduce proportionality as an alternative to
#' correlation for relative data. Quinn et al. (2017) describe phi_s and the
#' permutation estimate of the false discovery rate, as implemented in the
#' propr package. This function follows that implementation: its phi_s values
#' match propr's `"phs"` metric, and its permutations match propr's
#' `permutation_option = "sample-wise"`. Unlike propr, it caps the false
#' discovery rate at 1 and chooses a cutoff from the target false discovery
#' rate. The false discovery rates therefore rest on the propr implementation.
#'
#' @references Lovell, David, Vera Pawlowsky-Glahn, Juan José Egozcue, Samuel
#' Marguerat, and Jürg Bähler. 2015. “Proportionality: A Valid Alternative to
#' Correlation for Relative Data.” PLoS Computational Biology 11 (3): e1004075.
#'
#' @references Quinn, Thomas P., Mark F. Richardson, David Lovell, and Tamsyn M.
#' Crowley. 2017. “Propr: An R-Package for Identifying Proportionally Abundant
#' Features Using Compositional Data Analysis.” Scientific Reports 7 (1): 16252.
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
#'       rate). The estimate is the expected number of false discoveries,
#'       from permutations of the data, divided by the number of discoveries.
#'       It is capped at 1, since permuted data can give more discoveries than
#'       the real data.}
#'     \item{`cutoff`}{The cutoff just before the first one whose false
#'       discovery rate is at least `target_false_discovery_rate`, a single
#'       number taken from `cutoffs`. When no cutoff reaches the target, it is
#'       the largest cutoff, with a warning that larger cutoffs might also
#'       stay below the target. When the first cutoff already reaches the
#'       target, it is `NA_real_`, with a warning that smaller cutoffs might
#'       not.}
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
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)
  assert_data_type(x, allowed = "clr", call = user_call)

  tmp <- x$counts
  validate_phis_inputs(
    sample_x_feature_clr = tmp,
    permutation_count = permutation_count,
    target_false_discovery_rate = target_false_discovery_rate,
    call = user_call
  )
  validate_phis_cutoffs(cutoffs, call = user_call)

  # Names carry no meaning, so drop them (as.double() does) so they cannot
  # reach the result or provenance. Integer input becomes double so the cutoff
  # column is always double.
  cutoffs <- as.double(cutoffs)

  main_result <- tmp |>
    estimate_phis_no_replicates(
      cutoffs = cutoffs,
      permutation_count = permutation_count,
      target_false_discovery_rate = target_false_discovery_rate,
      call = user_call
    )

  result <- list(
    values = main_result$values,
    false_discovery_rates = main_result$false_discovery_rates,
    cutoff = main_result$cutoff
  )

  proportionality <- new_proportionality(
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

  audit_proportionality(proportionality)

  proportionality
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

#' Convert proportionality to a data frame
#'
#' Flattens the `values` matrix of a proportionality object into one row per
#' pair of features, ready for plotting (e.g., with ggplot2). Each unordered
#' pair appears once, and a feature is never paired with itself. Use the
#' `values` field of `x` for the full matrix (e.g., for a heatmap).
#'
#' To annotate the plot, for example with taxonomy, join the data frame to the
#' feature annotations twice, once by `feature_id_1` and once by
#' `feature_id_2`.
#'
#' @param x A `micropraxis_proportionality` object, as returned by
#'   [symmetric_phi()].
#'
#' @param row.names Provide row names for the output data frame.
#'
#' @param ... Any additional arguments to this function are ignored.
#'
#' @return A data frame with these columns:
#'   \describe{
#'     \item{`feature_id_1`, `feature_id_2`}{The feature IDs of the pair.
#'       `feature_id_1` comes before `feature_id_2` in the feature order of
#'       `x`, and rows are ordered by `feature_id_1`, then by `feature_id_2`.}
#'     \item{`method`}{The name of the proportionality measure, such as
#'       `"symmetric_phi"`.}
#'     \item{`value`}{The proportionality of the two features. Degenerate
#'       pairs are `Inf`, as in the `values` field of `x`.}
#'     \item{`discovery`}{`TRUE` when `value` is strictly less than the
#'       `cutoff` field of `x`, so the pair counts as a discovery, and `FALSE`
#'       otherwise. It is `NA` for every pair when `cutoff` is `NA`.}
#'   }
#'
#' @export
as.data.frame.micropraxis_proportionality <- function(
  x,
  row.names = NULL,
  ...
) {
  check_object_version(x, call = sys.call(-1L))
  # The lower triangle in column-major order lists each pair once, ordered by
  # the column (first feature), then the row (second feature).
  pairs <- lower.tri(x$values)
  feature_ids <- rownames(x$values)
  values <- x$values[pairs]
  result <- data.frame(
    feature_id_1 = feature_ids[col(x$values)[pairs]],
    feature_id_2 = feature_ids[row(x$values)[pairs]],
    method = x$method,
    value = values,
    # Strictly less than, matching how symmetric_phi() counts discoveries.
    # An NA cutoff makes every comparison NA.
    discovery = values < x$cutoff
  )
  rownames(result) <- row.names

  result
}

# Called at the end of proportionality-producing functions (e.g. symmetric_phi)
# to verify the package produced a well-formed object. Throws internal_error on
# failure.
audit_proportionality <- function(x) {
  audit_object_version(x)
}

validate_phis_inputs <- function(
  sample_x_feature_clr,
  permutation_count,
  target_false_discovery_rate,
  call
) {
  assert_whole_number_at_least_one(
    permutation_count,
    argument = "permutation_count",
    call = call
  )

  # A target of 0 is excluded because every estimated false discovery rate is
  # at least 0, so the first cutoff would always reach it and the chosen cutoff
  # would always be NA. Unchecked, NA would reach the >= comparison and
  # silently select the largest cutoff, and a vector would be recycled across
  # the cutoffs.
  if (
    !is.numeric(target_false_discovery_rate) ||
      length(target_false_discovery_rate) != 1 ||
      !is.finite(target_false_discovery_rate) ||
      target_false_discovery_rate <= 0 ||
      target_false_discovery_rate > 1
  ) {
    stop_argument(
      "target_false_discovery_rate must be a single number greater than 0 and at most 1",
      call = call
    )
  }

  # A valid dataset always holds a matrix, so failing this check means the
  # package built an invalid object.
  if (!is.matrix(sample_x_feature_clr)) {
    stop_internal("the CLR data must be a matrix", call = call)
  }

  if (nrow(sample_x_feature_clr) < 2) {
    stop_argument("symmetric_phi requires at least two samples", call = call)
  }

  # A valid dataset always has at least two features, so failing this check
  # means the package built an invalid object.
  if (ncol(sample_x_feature_clr) < 2) {
    stop_internal("symmetric_phi requires at least two features", call = call)
  }
}

# Native counting assumes ordered cutoffs; require distinct thresholds too.
validate_phis_cutoffs <- function(cutoffs, call) {
  # Checked before the order test: is.unsorted() returns NA for NA input.
  if (
    !is.numeric(cutoffs) ||
      length(cutoffs) == 0 ||
      !all(is.finite(cutoffs))
  ) {
    stop_argument(
      "cutoffs must be a non-empty numeric vector of finite values",
      call = call
    )
  }

  if (is.unsorted(cutoffs, strictly = TRUE)) {
    stop_argument(
      "cutoffs must be in strictly increasing order",
      call = call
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
  target_false_discovery_rate,
  call
) {
  result <- glue_estimate_phis_no_replicates(
    sample_x_feature_clr,
    cutoffs,
    permutation_count
  )

  # The estimate is the expected number of false discoveries (from the
  # permutations) over the observed number of discoveries, which exceeds 1 when
  # the permuted data give more discoveries than the real data. A rate can't be
  # above 1, so cap it. The cutoff chosen below is the same either way, since
  # target_false_discovery_rate is at most 1. A cutoff with no discoveries gives
  # Inf, capped to 1 as well, when the permutations had some, and NaN, which
  # pmin() keeps, when they had none.
  result$false_discovery_rates <- pmin(result$false_discovery_rates, 1)

  rownames(
    result$values
  ) <- colnames(sample_x_feature_clr)
  colnames(
    result$values
  ) <- colnames(sample_x_feature_clr)

  # Stopping at the first crossing is deliberate, even though the estimated
  # false discovery rate may not increase with the cutoff. Choosing the largest
  # cutoff below the target instead could pick one past a stricter cutoff that
  # exceeds the target. Stopping at the first crossing guarantees that every
  # stricter cutoff also meets the target.
  first_gte_index <- which(
    result$false_discovery_rates >= target_false_discovery_rate
  )[1]

  # Extract the value directly before it (index - 1)
  # (We include a check to make sure an element actually exists before it)
  # Both edge cases warn because the answer is bounded by the cutoff grid the
  # user supplied, not by the data: a smaller (or larger) cutoff that was not
  # tried might have been chosen. A single cutoff is always one of these edges,
  # so it always warns, which is intended: one cutoff cannot locate the target.
  if (is.na(first_gte_index)) {
    cutoff <- cutoffs[length(cutoffs)]
    warn_micropraxis(
      paste(
        "every cutoff has a false discovery rate below",
        "target_false_discovery_rate, so cutoff is the largest one;",
        "larger cutoffs might also stay below the target"
      ),
      call = call
    )
  } else if (first_gte_index == 1) {
    # NA rather than NULL keeps the field a length-1 double, and comparisons
    # against it propagate NA instead of silently returning logical(0).
    cutoff <- NA_real_
    warn_micropraxis(
      paste(
        "the first cutoff already has a false discovery rate at or above",
        "target_false_discovery_rate, so cutoff is NA;",
        "smaller cutoffs might reach the target"
      ),
      call = call
    )
  } else {
    cutoff <- cutoffs[first_gte_index - 1]
  }
  result$cutoff <- cutoff

  result$false_discovery_rates <- data.frame(
    cutoff = cutoffs,
    false_discovery_rate = result$false_discovery_rates,
    row.names = NULL
  )

  result
}
