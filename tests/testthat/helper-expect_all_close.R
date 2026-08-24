# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# null-coalescing operator
`%||%` <- function(a, b) if (is.null(a)) b else a

#' Expect that actual and expected are within a combined absolute + relative
#' tolerance (numpy-style: |actual - expected| <= atol + rtol * |expected|).
#'
#' @param actual
#'   Numeric vector of actual values.
#' @param expected
#'   Numeric vector of expected values.
#' @param relative_tolerance
#'   Relative tolerance (fraction of |expected|). Set to NULL (default) or 0
#'   to disable the relative component. Note: if both tolerances are NULL/0,
#'   any nonzero difference fails.
#' @param absolute_tolerance
#'   Absolute tolerance (floor on the difference). Set to NULL (default) or 0
#'   to disable the absolute component. Note: if both tolerances are NULL/0,
#'   any nonzero difference fails.
#' @param info
#'   Optional label for error messages.
expect_all_close <- function(
  actual,
  expected,
  relative_tolerance = NULL,
  absolute_tolerance = NULL,
  info = NULL
) {
  relative_tolerance <- relative_tolerance %||% 0
  absolute_tolerance <- absolute_tolerance %||% 0

  fmt_tol <- function(x) if (x == 0) "N/A" else sprintf("%.9f", x)

  if (length(actual) != length(expected)) {
    testthat::fail(paste0(
      "actual and expected must have the same length",
      if (!is.null(info)) paste0(" [", info, "]") else "",
      ":\n",
      "  length(actual)   = ",
      length(actual),
      "\n",
      "  length(expected) = ",
      length(expected)
    ))
  }

  abs_diff <- abs(actual - expected)
  rel_diff <- abs_diff / abs(expected)
  threshold <- absolute_tolerance + relative_tolerance * abs(expected)
  bad <- abs_diff > threshold

  if (any(bad)) {
    bad_labels <- names(actual)[bad]
    if (is.null(bad_labels)) {
      bad_labels <- which(bad)
    }

    details <- sprintf(
      "  %20s  actual=%.9f  expected=%.9f  abs_diff=%.9f (atol=%s)  rel_diff=%.9f (rtol=%s)",
      bad_labels,
      actual[bad],
      expected[bad],
      abs_diff[bad],
      fmt_tol(absolute_tolerance),
      rel_diff[bad],
      fmt_tol(relative_tolerance)
    )

    testthat::fail(paste0(
      length(bad_labels),
      " value(s) of ",
      length(actual),
      " exceed tolerance",
      " (atol=",
      fmt_tol(absolute_tolerance),
      ", rtol=",
      fmt_tol(relative_tolerance),
      ")",
      if (!is.null(info)) paste0(" [", info, "]") else "",
      ":\n",
      paste(details, collapse = "\n")
    ))
  }

  testthat::pass()
}
