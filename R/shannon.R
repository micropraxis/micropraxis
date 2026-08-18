# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Shannon diversity index
#'
#' Computes the Shannon diversity index for each sample in a micropraxis object.
#' Shannon entropy is calculated as:
#'
#' `H = -sum(p * log(p, base))`
#'
#' where `p` is the vector of relative abundances for a sample. Zeros are
#' excluded before calculation, consistent with the convention that
#' `0 * log(0) = 0`.
#'
#' @param x An object with `data_type` `"counts"` or `"proportions"`.
#' @param base The base of the logarithm. Common options are `2` for bits,
#'   `10` for decimal digits, or `exp(1)` for nats.
#'
#' @return An `alpha` object.
#'
#' @export
#'
shannon <- function(x, base) UseMethod("shannon")

#' @rdname shannon
#' @export
shannon.default <- function(x, base) {
  stop_dispatch(
    generic = "shannon",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname shannon
#' @export
shannon.micropraxis_mpd <- function(x, base) {
  validate_mpd(x)
  assert_data_type(
    x,
    allowed = c("counts", "proportions"),
    call = "shannon"
  )

  main_shannon_values <- do_shannon(counts(x), base)

  assemble_shannon(x, base, main_shannon_values)
}

#' @rdname shannon
#' @export
shannon.micropraxis_dirichlet_community_estimates <- function(x, base) {
  validate_community_estimates(x)
  assert_data_type(x, allowed = "proportions", call = "shannon")

  replicate_shannon_values <- replicate_shannon_values(x, base)

  main_shannon_values <- apply(replicate_shannon_values, 1, mean, na.rm = TRUE)

  assemble_quantified_shannon(
    x = x,
    base = base,
    main_shannon_values = main_shannon_values,
    replicate_shannon_values = replicate_shannon_values
  )
}

#' @rdname shannon
#' @export
shannon.micropraxis_divnet_community_estimates <- function(x, base) {
  validate_community_estimates(x)
  assert_data_type(x, allowed = "proportions", call = "shannon")

  replicate_shannon_values <- replicate_shannon_values(x, base)

  main_shannon_values <- do_shannon(community_estimate(x), base)

  assemble_quantified_shannon(
    x = x,
    base = base,
    main_shannon_values = main_shannon_values,
    replicate_shannon_values = replicate_shannon_values
  )
}

replicate_shannon_values <- function(x, base) {
  replicate_shannon_values <- sapply(replicates(x), do_shannon, base = base)
  # When x has only one sample, sapply returns a vector instead of a matrix.
  # Force it to a matrix so that apply() works correctly in both cases.
  if (!is.matrix(replicate_shannon_values)) {
    # TODO: make sure there's a test for this
    replicate_shannon_values <- matrix(
      replicate_shannon_values,
      nrow = 1,
      dimnames = list(x$sample_ids, NULL)
    )
  }

  replicate_shannon_values
}


assemble_shannon <- function(x, base, main_shannon_values) {
  names(main_shannon_values) <- sample_ids(x)

  provenance <- provenance(x) |>
    append_step(step = "shannon", args = list(base = base), call = match.call())

  new_alpha(
    values = main_shannon_values,
    method = "shannon",
    provenance = provenance
  ) |>
    audit_alpha()
}

assemble_quantified_shannon <- function(
  x,
  base,
  main_shannon_values,
  replicate_shannon_values
) {
  variances <- apply(replicate_shannon_values, 1, stats::var, na.rm = TRUE)

  if (length(main_shannon_values) != length(variances)) {
    stop_internal("main_shannon_values and variances must have the same length")
  }

  provenance <- provenance(x) |>
    append_step(step = "shannon", args = list(base = base), call = match.call())

  new_quantified_alpha(
    values = main_shannon_values,
    variances = variances,
    method = "shannon",
    provenance = provenance
  ) |>
    audit_quantified_alpha()
}

do_shannon <- function(sample_x_feature_data, base) {
  apply(sample_x_feature_data, 1, do_shannon_sample, base = base)
}

do_shannon_sample <- function(sample, base) {
  proportions <- sample / sum(sample)
  proportions <- proportions[proportions > 0]
  -sum(proportions * log(proportions, base = base))
}
