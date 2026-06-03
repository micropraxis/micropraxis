# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Shannon diversity index
#'
#' Computes the Shannon diversity index for each sample in an `mpd` object.
#' Shannon entropy is calculated as:
#'
#' `H = -sum(p * log(p, base))`
#'
#' where `p` is the vector of relative abundances for a sample. Zeros are
#' excluded before calculation, consistent with the convention that
#' `0 * log(0) = 0`.
#'
#' @param x An `community_estimates` object.
#' @param base The base of the logarithm. Common options are `2` for bits,
#'   `10` for decimal digits, or `exp(1)` for nats.
#'
#' @return An `alpha2` object.
#'
#' @export
#'
shannon2 <- function(x, base) {
  validate_community_estimates(x)

  if (x$method == "dirichlet") {
    values <- x$replicates |>
      sapply(do_shannon, base = 2) |>
      apply(1, mean, na.rm = TRUE)
  } else {
    values <- do_shannon(x$community_estimate, base)
  }

  variances <- x$replicates |>
    sapply(do_shannon, base = 2) |>
    apply(1, stats::var, na.rm = TRUE)

  # TODO: use our normal assert error
  stopifnot(length(values) == length(variances))

  provenance <- x$provenance |>
    append_step(step = "shannon", args = list(base = base))

  new_alpha2(
    values = values,
    variances = variances,
    method = "shannon",
    # TODO: this will break because community estimates no longer carries mpd
    mpd = x$mpd,
    community_estimates = x,
    provenance = provenance
  ) |>
    audit_alpha2()
}

do_shannon <- function(sample_x_feature_data, base) {
  apply(sample_x_feature_data, 1, do_shannon_sample, base = base)
}

do_shannon_sample <- function(sample, base) {
  proportions <- sample / sum(sample)
  proportions <- proportions[proportions > 0]
  -sum(proportions * log(proportions, base = base))
}
