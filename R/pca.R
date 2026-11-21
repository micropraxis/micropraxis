# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

new_pca <- function(values, pc_variance, provenance) {
  structure(
    list(
      values = values,
      pc_variance = pc_variance,
      provenance = provenance
    ),
    class = c(
      "micropraxis_pca",
      "micropraxis"
    )
  )
}

new_quantified_pca <- function(values, variances, pc_variance, provenance) {
  structure(
    list(
      values = values,
      variances = variances,
      pc_variance = pc_variance,
      provenance = provenance
    ),
    class = c(
      "micropraxis_quantified_pca",
      "micropraxis_pca",
      "micropraxis"
    )
  )
}

#' Test whether an object is a PCA result.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_pca <- function(x) inherits(x, "micropraxis_pca")

#' Test whether an object is a quantified PCA result.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_quantified_pca <- function(x) inherits(x, "micropraxis_quantified_pca")

#' PCA -- Principal Component Analysis
#'
#' Perform principal component analysis (PCA) on centered log-ratio (CLR)
#' transformed data. Data are centered but not scaled, and the principal
#' components are computed with singular value decomposition.
#'
#' The input must have the `"clr"` data type; otherwise an error is raised.
#'
#' @section Methods:
#'
#' - `micropraxis_mpd`: PCA of the CLR-transformed counts. Returns a
#' `micropraxis_pca` object.
#' - `micropraxis_dirichlet_community_estimates`: PCA is performed on each
#' replicate of the community estimate, the signs of the axes are aligned across
#' replicates, and the main scores are the mean across replicates. Returns a
#' `micropraxis_quantified_pca` object.
#' - `micropraxis_divnet_community_estimates`: the main scores come from the PCA
#' of the community estimate itself, and replicate PCAs are used to quantify
#' uncertainty. Returns a `micropraxis_quantified_pca` object.
#'
#' @param x An object to analyze. Must be a `micropraxis_mpd` or a community
#' estimates object (Dirichlet or DivNet) with the `"clr"` data type.
#'
#' @return A `micropraxis_pca` object holding the principal component scores
#' (samples in rows, components in columns) and provenance. For community
#' estimates, a `micropraxis_quantified_pca` object, which additionally holds
#' the variance of each score across replicates. Use [is_pca()] and
#' [is_quantified_pca()] to test the result, if necessary.
#'
#' @export
pca <- function(x) UseMethod("pca")

#' @rdname pca
#' @export
pca.default <- function(x) {
  stop_dispatch(
    generic = "pca",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname pca
#' @export
pca.micropraxis_mpd <- function(x) {
  validate_mpd(x)
  assert_data_type(x, allowed = "clr", call = "pca")

  main_pc_scores <- do_pca(
    counts(x),
    scale_data = FALSE,
    max_pc = Inf
  )

  assemble_pca(x = x, main_pc_scores = main_pc_scores)
}


#' @rdname pca
#' @export
pca.micropraxis_dirichlet_community_estimates <- function(x) {
  validate_community_estimates(x)
  assert_data_type(x, allowed = "clr", call = "pca")

  replicate_pc_scores <- replicate_pc_scores(x)

  main_pc_scores <- replicate_pc_scores |>
    apply(c(1, 2), mean, na.rm = TRUE)

  assemble_quantified_pca(
    x = x,
    main_pc_scores = main_pc_scores,
    replicate_pc_scores = replicate_pc_scores
  )
}

#' @rdname pca
#' @export
pca.micropraxis_divnet_community_estimates <- function(x) {
  validate_community_estimates(x)
  assert_data_type(x, allowed = "clr", call = "pca")

  replicate_pc_scores <- replicate_pc_scores(x)

  main_pc_scores <- do_pca(
    community_estimate(x),
    scale_data = FALSE,
    max_pc = Inf
  )

  assemble_quantified_pca(
    x = x,
    main_pc_scores = main_pc_scores,
    replicate_pc_scores = replicate_pc_scores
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

replicate_pc_scores <- function(x) {
  replicates(x) |>
    lapply(function(sample_by_feature_matrix) {
      result <- do_pca(
        sample_by_feature_matrix,
        scale_data = FALSE,
        max_pc = Inf
      )

      result$pc_scores
    }) |>
    fix_ordination_signs() |>
    simplify2array()
}

assemble_pca <- function(x, main_pc_scores) {
  new_pca(
    values = main_pc_scores,
    # TODO!
    pc_variance = c(),
    provenance = provenance(x) |>
      append_step(step = "pca", args = list(), call = match.call())
  )
}


assemble_quantified_pca <- function(x, main_pc_scores, replicate_pc_scores) {
  # Stack the list of n_samples X n_axes matrices into a single n_samples X
  # n_axes X n_replicates 3D array, then apply var() over MARGIN = c(1, 2) to
  # compute the variance at each [i, j] position across all replicates.
  variance_of_pc_scores <- replicate_pc_scores |>
    apply(c(1, 2), stats::var, na.rm = TRUE)

  new_quantified_pca(
    values = main_pc_scores,
    variances = variance_of_pc_scores,
    # TODO!
    pc_variance = c(),
    provenance = provenance(x) |>
      append_step(step = "pca", args = list(), call = match.call())
  )
}

# Principal components analysis (PCA) calculated using singular value
# decomposition (SVD).
#
# Each row is an observation, each column is a variable. Each row will become a
# point in a biplot, and each column will become a vector in a biplot.
#
# https://github.com/mooreryan/biplotr/blob/master/R/pca.R
do_pca <- function(data, scale_data, max_pc) {
  principal_component_count <- min(nrow(data), ncol(data), max_pc)

  # E.g., c("PC1", "PC2", ...)
  pc_names <- unlist(lapply(seq_len(principal_component_count), function(n) {
    paste("PC", n, sep = "")
  }))

  centered_data <- scale(data, center = TRUE, scale = FALSE)

  decomposition <- svd(
    centered_data,
    nu = principal_component_count,
    nv = principal_component_count
  )

  singular_values <- decomposition$d

  if (ncol(decomposition$u) != ncol(decomposition$v)) {
    stop_internal(
      "decomposition$u and decomposition$v must have the same number of columns"
    )
  }

  # svd() will always calculate all singular values. We may need fewer for
  # matrix multiplication.
  singular_values_for_matrix_multiplication <- diag(decomposition$d[
    seq_len(ncol(decomposition$u))
  ])

  left_singular_vectors <- decomposition$u
  rownames(left_singular_vectors) <- rownames(data)
  colnames(left_singular_vectors) <- pc_names

  right_singular_vectors <- decomposition$v
  rownames(right_singular_vectors) <- colnames(data)
  colnames(right_singular_vectors) <- pc_names

  # Eigenvalues show variances of their respective PCs.
  # Eigenvalues (lambda) are lambda = svals ** 2
  # (https://stats.stackexchange.com/a/134283)

  # Variance explained for each PC
  pc_variance <- singular_values**2 / sum(singular_values**2) * 100

  # Cumulative variance as you add more and more PCs
  cumulative_variance <- cumsum(pc_variance)

  # Principal component scores, i.e., the rows projected into latent PC space.
  pc_scores <- left_singular_vectors %*%
    singular_values_for_matrix_multiplication
  rownames(pc_scores) <- rownames(data)
  colnames(pc_scores) <- pc_names

  # Scaled to unit variance
  pc_scores_scaled <- left_singular_vectors * sqrt(nrow(data) - 1)
  rownames(pc_scores_scaled) <- rownames(data)
  colnames(pc_scores_scaled) <- pc_names

  # Note that in the biplots, these will be scaled to look good with the plotted
  # data.  Loadings (len. of arrows ~ SD of orig vars, scalar
  # products between 2 arrows ~ covariance between them, cosine of
  # angles between 2 arrows ~ correlations between orig vars)
  variable_loadings <- right_singular_vectors %*%
    singular_values_for_matrix_multiplication /
    sqrt(nrow(data) - 1)
  rownames(variable_loadings) <- colnames(data)
  colnames(variable_loadings) <- pc_names

  list(
    singular_values = singular_values,
    left_singular_vectors = left_singular_vectors,
    right_singular_vectors = right_singular_vectors,
    pc_variance = pc_variance,
    cumulative_pc_variance = cumulative_variance,
    pc_scores = pc_scores,
    scaled_pc_scores = pc_scores_scaled,
    variable_loadings = variable_loadings
  )
}
