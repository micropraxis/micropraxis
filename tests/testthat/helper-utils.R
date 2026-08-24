# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

counts_to_proportions <- function(samples_x_taxa) {
  apply(samples_x_taxa, 1, function(sample) {
    sample / sum(sample)
  }) |>
    t()
}
