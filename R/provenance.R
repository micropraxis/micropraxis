# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

add_step <- function(x, step, args = list()) {
  x$provenance <- append_step(x$provenance, step = step, args = args)

  x
}

new_provenance <- function() {
  list()
}

# Example:
# provenance <- new_provenance() |>
#   append_step(step = "shannon", args = list(base = base))
#
append_step <- function(provenance, step, args = list()) {
  append(provenance, list(list(step = step, args = args)))
}
