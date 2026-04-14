# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Shannon diversity index
#'
#' Computes the Shannon diversity index for each sample in an `mvd` object.
#' Shannon entropy is calculated as:
#'
#' `H = -sum(p * log(p, base))`
#'
#' where `p` is the vector of relative abundances for a sample. Zeros are
#' excluded before calculation, consistent with the convention that
#' `0 * log(0) = 0`.
#'
#' @param x An `mvd` object with `data_type` `"counts"` or
#'   `"relative_abundance"`.
#' @param base The base of the logarithm. Common options are `2` for bits,
#'   `10` for decimal digits, or `exp(1)` for nats.
#'
#' @return An `alpha` object.
#'
#' @export
#'
shannon <- function(x, base) {
  validate_mvd(x)

  assert_data_type(
    x,
    allowed = c("counts", "proportions"),
    call = "shannon"
  )

  values <- apply(x$counts, 1, function(row) {
    proportions <- row / sum(row)
    proportions <- proportions[proportions > 0]
    -sum(proportions * log(proportions, base = base))
  })

  provenance <- x$provenance |>
    append_step(step = "shannon", args = list(base = base))

  new_alpha(
    values = values,
    method = "shannon",
    mvd = x,
    provenance = provenance
  ) |>
    audit_alpha()
}
