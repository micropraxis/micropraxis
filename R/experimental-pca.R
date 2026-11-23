# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

new_quantified_pca <- function(
  values,
  variances,
  proportion_explained,
  provenance
) {
  structure(
    list(
      values = values,
      variances = variances,
      proportion_explained = proportion_explained,
      provenance = provenance
    ),
    class = c(
      "micropraxis_quantified_pca",
      "micropraxis_pca",
      "micropraxis"
    )
  )
}

#' Test whether an object is a quantified PCA result.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_quantified_pca <- function(x) inherits(x, "micropraxis_quantified_pca")

#' @rdname as.data.frame.micropraxis_pca
#' @export
as.data.frame.micropraxis_quantified_pca <- function(x, row.names = NULL, ...) {
  result <- NextMethod()

  variances <- x$variances
  colnames(variances) <- paste0(colnames(variances), "_variance")

  # Scores and variances come from the same samples x components layout, so the
  # rows line up without a join.
  result <- cbind(result, variances)
  rownames(result) <- row.names

  result
}

#' @rdname pca
#' @export
pca.micropraxis_dirichlet_community_estimates <- function(x) {
  validate_community_estimates(x)
  assert_data_type(x, allowed = "clr", call = "pca")

  replicate_results <- replicate_pcas(x)

  main_pc_scores <- replicate_results$pc_scores |>
    apply(c(1, 2), mean, na.rm = TRUE)

  # Each replicate is a real PCA, so each column is a proportion vector summing
  # to 1 (ranked by eigenvalue, so unaffected by sign flips). The mean of such
  # vectors also sums to 1.
  #
  # A replicate in which every sample is identical has zero total variance, so
  # its proportions are 0/0 = NaN. It says nothing about how variance splits
  # across PCs, so it is left out of the mean rather than messing it up.
  #
  proportion_explained <- rowMeans(
    replicate_results$proportion_explained,
    na.rm = TRUE
  )

  assemble_quantified_pca(
    x = x,
    main_pc_scores = main_pc_scores,
    replicate_pc_scores = replicate_results$pc_scores,
    proportion_explained = proportion_explained
  )
}

#' @rdname pca
#' @export
pca.micropraxis_divnet_community_estimates <- function(x) {
  validate_community_estimates(x)
  assert_data_type(x, allowed = "clr", call = "pca")

  replicate_results <- replicate_pcas(x)

  main_pca <- do_pca(
    community_estimate(x),
    scale_data = FALSE,
    max_pc = Inf
  )

  assemble_quantified_pca(
    x = x,
    main_pc_scores = main_pca$pc_scores,
    replicate_pc_scores = replicate_results$pc_scores,
    proportion_explained = main_pca$proportion_explained
  )
}

# Rows are points/observations/samples, columns are the new axes (eg PCs for PCA)
fix_ordination_signs <- function(ordinations) {
  if (length(ordinations) <= 1) {
    stop_internal("ordinations must have at least two elements")
  }

  num_axes <- ncol(ordinations[[1]])

  for (axis in seq_len(num_axes)) {
    for (i in seq_len(length(ordinations) - 1)) {
      a <- ordinations[[i]]
      b <- ordinations[[i + 1]]

      # Check the correlation between this ordination and the next one in the list, for the current axis.
      cc <- stats::cor(a[, axis], b[, axis]) |> round(4)
      # cor() returns NA when both vectors are near-constant (e.g., trailing PCoA
      # axes where scores are indistinguishable from zero); treat as correlation 1
      # to skip the flip, since the sign is meaningless for these axes anyway.
      if (is.na(cc)) {
        warn_micropraxis(paste0(
          "cor for replicate ",
          i,
          " axis ",
          axis,
          " was NA.",
          " This typically indicates a near-constant trailing PCoA axis (scores",
          " indistinguishable from zero); sign alignment will be skipped for this axis."
        ))
        cc <- 1
      }

      # If it's negative we probably had a sign change.  Seems to work well in practice, but could use more thorough testing.
      if (cc < 0) {
        ordinations[[i + 1]][, axis] <-
          ordinations[[i + 1]][, axis] * -1

        # Check
        a <- ordinations[[i]]
        b <- ordinations[[i + 1]]
        cc_new <- stats::cor(a[, axis], b[, axis]) |> round(4)
        cc_new <- ifelse(is.na(cc_new), 1, cc_new)

        if (!(cc_new >= cc && cc_new > 0)) {
          stop_internal("correlation check (cc) failed")
        }
      }
    }
  }

  ordinations
}

# Runs a PCA on each replicate. Returns a list with:
# - pc_scores: sign-aligned scores as a samples x components x replicates array
# - proportion_explained: a components x replicates matrix
replicate_pcas <- function(x) {
  results <- replicates(x) |>
    lapply(function(sample_by_feature_matrix) {
      do_pca(
        sample_by_feature_matrix,
        scale_data = FALSE,
        max_pc = Inf
      )
    })

  pc_scores <- results |>
    lapply(function(result) result$pc_scores) |>
    fix_ordination_signs() |>
    simplify2array()

  proportion_explained <- results |>
    lapply(function(result) result$proportion_explained) |>
    do.call(what = cbind)

  list(
    pc_scores = pc_scores,
    proportion_explained = proportion_explained
  )
}

assemble_quantified_pca <- function(
  x,
  main_pc_scores,
  replicate_pc_scores,
  proportion_explained
) {
  assert_variance_present(proportion_explained)

  # Stack the list of n_samples X n_axes matrices into a single n_samples X
  # n_axes X n_replicates 3D array, then apply var() over MARGIN = c(1, 2) to
  # compute the variance at each [i, j] position across all replicates.
  variance_of_pc_scores <- replicate_pc_scores |>
    apply(c(1, 2), stats::var, na.rm = TRUE)

  new_quantified_pca(
    values = main_pc_scores,
    variances = variance_of_pc_scores,
    proportion_explained = proportion_explained,
    provenance = provenance(x) |>
      append_step(step = "pca", args = list(), call = match.call())
  ) |>
    audit_pca()
}
