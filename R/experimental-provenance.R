# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' @rdname provenance
#' @export
provenance.micropraxis_quantified_permanova <- function(x) {
  x$provenance
}

#' @rdname provenance
#' @export
provenance.micropraxis_quantified_permdisp <- function(x) {
  x$provenance
}

#' @rdname provenance
#' @export
provenance.micropraxis_quantified_proportionality <- function(x) {
  x$provenance
}

#' @rdname add_step
#' @export
add_step.micropraxis_dirichlet_community_estimates <- function(
  x,
  step,
  args,
  call
) {
  do_add_step(x, step, args, call)
}
