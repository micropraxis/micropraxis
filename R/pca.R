# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

new_pca <- function(values, proportion_explained, provenance) {
  structure(
    list(
      values = values,
      proportion_explained = proportion_explained,
      provenance = provenance
    ),
    class = c(
      "micropraxis_pca",
      "micropraxis"
    )
  )
}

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

# Shared invariant checks for all pca objects. stop_fn controls which error
# class is thrown.
check_pca_fields <- function(x, stop_fn) {
  values <- x$values
  proportion_explained <- x$proportion_explained

  # Type checks --------------------------------------------------------------

  if (!is.matrix(values) || !is.numeric(values)) {
    stop_fn("values must be a numeric matrix")
  }

  if (!is.numeric(proportion_explained) || anyNA(proportion_explained)) {
    stop_fn("proportion_explained must be a non-NA numeric vector")
  }

  # Structure checks ---------------------------------------------------------

  if (any(proportion_explained < 0)) {
    stop_fn("proportion_explained must be non-negative")
  }

  # Proportions are computed with floating point arithmetic, so allow for
  # rounding error when every component is kept and the sum should be exactly 1.
  if (sum(proportion_explained) > 1 + sqrt(.Machine$double.eps)) {
    stop_fn("proportion_explained must not sum to more than 1")
  }

  # Cross-field consistency checks -------------------------------------------

  if (length(proportion_explained) != ncol(values)) {
    stop_fn("length of proportion_explained must equal ncol(values)")
  }

  if (!identical(names(proportion_explained), colnames(values))) {
    stop_fn("names(proportion_explained) must be identical to colnames(values)")
  }

  x
}

# Called at the end of pca-producing functions to verify the package produced a
# well-formed object. Throws internal_error on failure.
audit_pca <- function(x) {
  check_pca_fields(x, stop_fn = stop_internal)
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

#' Convert a PCA result to a data frame
#'
#' Returns the principal component scores as a data frame with one row per
#' sample, ready for plotting (e.g., with ggplot2). Join it to sample data by
#' the `Sample` column to annotate the plot. Use [proportion_explained()] for
#' the per-component proportion of variance explained (e.g., for axis labels).
#'
#' @param x A `micropraxis_pca` or `micropraxis_quantified_pca` object, as
#' returned by [pca()].
#'
#' @param row.names Provide row names for the output data frame.
#'
#' @param ... Any additional arguments to this function are ignored.
#'
#' @return A data frame with a `Sample` column followed by one column per
#' principal component (`PC1`, `PC2`, ...). For a `micropraxis_quantified_pca`,
#' these are followed by the variance of each score across replicates
#' (`PC1_variance`, `PC2_variance`, ...).
#'
#' @export
as.data.frame.micropraxis_pca <- function(x, row.names = NULL, ...) {
  result <- data.frame(
    Sample = rownames(x$values),
    x$values,
    check.names = FALSE
  )
  rownames(result) <- row.names

  result
}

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
#' @section Proportion of variance explained:
#'
#' Every result carries the proportion of total variance explained by each
#' principal component, available with [proportion_explained()]. It is a named
#' numeric vector (`PC1`, `PC2`, ...) with one entry per column of the scores.
#' Each entry is in \[0, 1\], and the entries sum to 1 when all components are
#' kept.
#'
#' - `micropraxis_mpd`: from the PCA of the CLR-transformed counts.
#' - `micropraxis_divnet_community_estimates`: from the PCA of the community
#' estimate, i.e., the same PCA that produces the main scores. Replicates are
#' not used.
#' - `micropraxis_dirichlet_community_estimates`: the mean, across replicates,
#' of each replicate PCA's proportions. Because the main scores are averages of
#' replicate scores, their variance is shrunken relative to any single
#' replicate. These proportions therefore describe the typical replicate PCA
#' rather than exactly matching the variance of the averaged scores.
#'
#' @return A `micropraxis_pca` object holding the principal component scores
#' (samples in rows, components in columns), the proportion of variance
#' explained by each component, and provenance. For community estimates, a
#' `micropraxis_quantified_pca` object, which additionally holds the variance of
#' each score across replicates. Use [is_pca()] and [is_quantified_pca()] to
#' test the result, if necessary.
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

  main_pca <- do_pca(
    counts(x),
    scale_data = FALSE,
    max_pc = Inf
  )

  assemble_pca(
    x = x,
    main_pc_scores = main_pca$pc_scores,
    proportion_explained = main_pca$proportion_explained
  )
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

# Proportions are NaN only when the data had zero total variance (every sample
# identical; for Dirichlet input, in every replicate). That is a property of the
# user's data, not a package bug, so report it as an assertion error before
# audit_pca() would report it as an internal one.
assert_variance_present <- function(proportion_explained) {
  if (anyNA(proportion_explained)) {
    stop_assertion(
      paste0(
        "cannot compute the proportion of variance explained because the ",
        "data have zero total variance (all samples are identical)"
      ),
      call = "pca"
    )
  }
}

assemble_pca <- function(x, main_pc_scores, proportion_explained) {
  assert_variance_present(proportion_explained)

  new_pca(
    values = main_pc_scores,
    proportion_explained = proportion_explained,
    provenance = provenance(x) |>
      append_step(step = "pca", args = list(), call = match.call())
  ) |>
    audit_pca()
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

  # Proportion of variance explained for each PC. The denominator uses all
  # singular values (svd() always returns all of them), so it is the total
  # variance even when only the first principal_component_count PCs are kept.
  proportion_explained <- (singular_values**2 / sum(singular_values**2))[
    seq_len(principal_component_count)
  ]
  names(proportion_explained) <- pc_names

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
    proportion_explained = proportion_explained,
    pc_scores = pc_scores,
    scaled_pc_scores = pc_scores_scaled,
    variable_loadings = variable_loadings
  )
}
