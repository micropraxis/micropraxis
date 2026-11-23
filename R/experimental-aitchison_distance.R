# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' @rdname aitchison_distance
#' @export
aitchison_distance.micropraxis_dirichlet_community_estimates <- function(x) {
  validate_community_estimates(x)

  assert_data_type(x, allowed = "clr", call = "aitchison_distance")

  replicate_distances <- replicate_distances(x)

  main_distances <- Reduce("+", replicate_distances) /
    length(replicate_distances)

  assemble_aitchison_distance_estimate(x, main_distances, replicate_distances)
}
