# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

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
