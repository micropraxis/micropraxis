# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Shannon diversity index
#'
#' Computes the Shannon diversity index for each sample in a
#' `community_estimates` object. Shannon entropy is calculated as:
#'
#' `H = -sum(p * log(p, base))`
#'
#' where `p` is the vector of relative abundances for a sample. Zeros are
#' excluded before calculation, consistent with the convention that
#' `0 * log(0) = 0`.
#'
#' @param x A `community_estimates` object with `data_type` `"proportions"`.
#' @param base The base of the logarithm. Common options are `2` for bits,
#'   `10` for decimal digits, or `exp(1)` for nats.
#'
#' @return An `alpha` object.
#'
#' @export
#'
shannon <- function(x, base) {
  validate_community_estimates(x)

  assert_data_type(x, allowed = "proportions", call = "shannon")

  rep_entropies <- sapply(x$replicates, do_shannon, base = 2)
  # When x has only one sample, sapply returns a vector instead of a matrix.
  # Force it to a matrix so that apply() works correctly in both cases.
  if (!is.matrix(rep_entropies)) {
    # TODO: make sure there's a test for this
    rep_entropies <- matrix(
      rep_entropies,
      nrow = 1,
      dimnames = list(x$sample_ids, NULL)
    )
  }

  if (x$method == "dirichlet") {
    values <- apply(rep_entropies, 1, mean, na.rm = TRUE)
  } else {
    values <- do_shannon(x$community_estimate, base)
  }

  variances <- apply(rep_entropies, 1, stats::var, na.rm = TRUE)

  # TODO: use our normal assert error
  stopifnot(length(values) == length(variances))

  provenance <- x$provenance |>
    append_step(step = "shannon", args = list(base = base))

  new_alpha(
    values = values,
    variances = variances,
    method = "shannon",
    community_estimates = x,
    provenance = provenance
  ) |>
    audit_alpha()
}

do_shannon <- function(sample_x_feature_data, base) {
  apply(sample_x_feature_data, 1, do_shannon_sample, base = base)
}

do_shannon_sample <- function(sample, base) {
  proportions <- sample / sum(sample)
  proportions <- proportions[proportions > 0]
  -sum(proportions * log(proportions, base = base))
}
