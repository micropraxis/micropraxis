# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Get the proportion of variance explained
#'
#' Returns the proportion of total variance explained by each principal
#' component of a PCA result. See the "Proportion of variance explained" section
#' of [pca()] for how it is computed for each input type.
#'
#' @param x A `micropraxis_pca` object, as returned by [pca()].
#'
#' @return A named numeric vector (`PC1`, `PC2`, ...) with one entry per
#' principal component. Each entry is in \[0, 1\], and the entries sum to 1 when
#' all components are kept.
#'
#' @export
proportion_explained <- function(x) UseMethod("proportion_explained")

#' @rdname proportion_explained
#' @export
proportion_explained.default <- function(x) {
  stop_dispatch(
    generic = "proportion_explained",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname proportion_explained
#' @export
proportion_explained.micropraxis_pca <- function(x) {
  check_object_version(x, call = "proportion_explained")
  x$proportion_explained
}
