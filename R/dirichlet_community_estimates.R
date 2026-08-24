# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Generate community estimates using Dirichlet distribution
#'
#' @param x An `mpd` object
#'
#' @param replicates The number of replicates to perform
#'
#' @param pseudocount Pseudocount (prior) to add to the counts
#'
#' @export
#'
dirichlet_community_estimates <- function(x, replicates, pseudocount) {
  UseMethod("dirichlet_community_estimates")
}

#' @rdname dirichlet_community_estimates
#' @export
dirichlet_community_estimates.default <- function(x, replicates, pseudocount) {
  stop_dispatch(
    generic = "dirichlet_community_estimates",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname dirichlet_community_estimates
#' @export
dirichlet_community_estimates.micropraxis_mpd <- function(
  x,
  replicates,
  pseudocount
) {
  # TODO: check args, and all the other usual checks

  new_provenance <- provenance(x) |>
    append_step(
      step = "dirichlet_community_estimates",
      args = list(replicates = replicates, pseudocount = pseudocount),
      call = match.call()
    )

  # Posterior mean composition: expected value of posterior distribution.
  community_estimate <- relative_abundance(x$counts + pseudocount)

  replicates <- lapply(seq_len(replicates), function(i) {
    simulate(x$counts, pseudocount)
  })

  result <- new_dirichlet_community_estimates(
    community_estimate = community_estimate,
    replicates = replicates,
    data_type = "proportions",
    sample_ids = sample_ids(x),
    feature_ids = feature_ids(x),
    sample_data = sample_data(x),
    provenance = new_provenance
  )

  result
}

relative_abundance <- function(counts) {
  counts / rowSums(counts)
}

# Counts is sample X feature count table
simulate <- function(counts, pseudocount) {
  result <- t(apply(counts + pseudocount, 1, function(alpha) {
    rdirichlet(1, alpha)
  }))

  colnames(result) <- colnames(counts)

  result
}
