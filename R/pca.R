# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

new_pca <- function(sample_scores, proportion_explained, provenance) {
  new_micropraxis_object(
    list(
      sample_scores = sample_scores,
      proportion_explained = proportion_explained
    ),
    class = "micropraxis_pca",
    attributes = list(micropraxis_provenance = provenance)
  )
}

# Shared invariant checks for all pca objects. stop_fn controls which error
# class is thrown.
check_pca_fields <- function(x, stop_fn) {
  sample_scores <- x$sample_scores
  proportion_explained <- x$proportion_explained

  # Type checks --------------------------------------------------------------

  if (!is.matrix(sample_scores) || !is.numeric(sample_scores)) {
    stop_fn("sample_scores must be a numeric matrix")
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

  if (length(proportion_explained) != ncol(sample_scores)) {
    stop_fn("length of proportion_explained must equal ncol(sample_scores)")
  }

  if (!identical(names(proportion_explained), colnames(sample_scores))) {
    stop_fn(paste(
      "names(proportion_explained) must be identical to",
      "colnames(sample_scores)"
    ))
  }

  x
}

# Called at the end of pca-producing functions to verify the package produced a
# well-formed object. Throws internal_error on failure.
audit_pca <- function(x) {
  audit_object_version(x)
  check_pca_fields(x, stop_fn = stop_internal)
  invisible(x)
}

#' Convert a PCA result to a data frame
#'
#' Returns the principal component scores as a data frame with one row per
#' sample, ready for plotting (e.g., with ggplot2). Join it to sample data by
#' the `sample_id` column to annotate the plot. Use the result's
#' `proportion_explained` field for the per-component proportion of variance
#' explained (e.g., for axis labels).
#'
#' @param x A `micropraxis_pca` object, as returned by [pca()].
#'
#' @param row.names Provide row names for the output data frame.
#'
#' @param ... Any additional arguments to this function are ignored.
#'
#' @return A data frame with a `sample_id` column followed by one column per
#' principal component (`pc1`, `pc2`, ...).
#'
#' @export
as.data.frame.micropraxis_pca <- function(x, row.names = NULL, ...) {
  check_object_version(x, call = sys.call(-1L))
  result <- data.frame(
    sample_id = rownames(x$sample_scores),
    x$sample_scores,
    check.names = FALSE
  )
  rownames(result) <- row.names

  result
}

#' PCA -- Principal Component Analysis
#'
#' Perform principal component analysis (PCA) on centered log-ratio (CLR)
#' transformed data. Data are centered but not scaled, and the principal
#' components are computed with singular value decomposition.
#'
#' The input must be CLR-transformed with [clr()]; otherwise an error is
#' raised.
#'
#' @param x An object to analyze. Must be a CLR-transformed
#' `micropraxis_dataset`.
#'
#' @section Proportion of variance explained:
#'
#' Every result carries the proportion of total variance explained by each
#' principal component, in the `proportion_explained` field. It is a named
#' numeric vector (`pc1`, `pc2`, ...) with one entry per column of the scores.
#' Each entry is in \[0, 1\], and the entries sum to 1 when all components are
#' kept.
#'
#' @return A `micropraxis_pca` object (see [micropraxis_classes]), a list with
#'   these fields:
#'   \describe{
#'     \item{`sample_scores`}{A numeric matrix of principal component scores,
#'       with one row per sample and one column per component. Row names are
#'       the sample IDs and column names `pc1`, `pc2`, and so on.}
#'     \item{`proportion_explained`}{A named numeric vector of the proportion
#'       of variance explained by each component, as described above.}
#'   }
#'   The provenance is available with [provenance()].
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
pca.micropraxis_dataset <- function(x) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)
  assert_data_type(x, allowed = "clr", call = user_call)

  main_pca <- do_pca(
    x$counts,
    scale_data = FALSE,
    max_pc = Inf
  )

  assert_variance_present(main_pca$proportion_explained, call = user_call)

  assemble_pca(
    x = x,
    main_pc_scores = main_pca$pc_scores,
    proportion_explained = main_pca$proportion_explained,
    call = match.call()
  )
}


# Proportions are NaN only when the data had zero total variance (every sample
# identical). That is a property of the user's data, not a package bug, so
# report it as a data error before audit_pca() would report it as an internal
# one. Called from the method rather than assemble_pca(), since only the method
# has the user's call.
assert_variance_present <- function(proportion_explained, call) {
  if (anyNA(proportion_explained)) {
    stop_data(
      paste0(
        "cannot compute the proportion of variance explained because the ",
        "data have zero total variance (all samples are identical)"
      ),
      call = call
    )
  }
}

# `call` is the user's call to the pca() method, recorded in provenance.
# match.call() here would record this helper's call instead.
assemble_pca <- function(x, main_pc_scores, proportion_explained, call) {
  pca_result <- new_pca(
    sample_scores = main_pc_scores,
    proportion_explained = proportion_explained,
    provenance = provenance(x) |>
      append_step(step = "pca", arguments = list(), call = call)
  )

  audit_pca(pca_result)

  pca_result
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

  # E.g., c("pc1", "pc2", ...)
  pc_names <- unlist(lapply(seq_len(principal_component_count), function(n) {
    paste("pc", n, sep = "")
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
      "decomposition$u and decomposition$v must have the same number of columns",
      call = quote(pca())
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
