# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Expect that all values in a numeric vector are greater than a threshold.
#'
#' @param x
#'   Named numeric vector of values.
#' @param threshold
#'   The exclusive lower bound. Values at or below this threshold are failures.
#' @param info
#'   Optional label for error messages.
expect_all_gt <- function(x, threshold, info = NULL) {
  bad <- x <= threshold

  if (any(bad)) {
    bad_labels <- names(x)[bad]
    if (is.null(bad_labels)) {
      bad_labels <- which(bad)
    }

    details <- sprintf(
      "  %20s  value=%.9f  threshold=%.9f",
      bad_labels,
      x[bad],
      threshold
    )

    testthat::fail(paste0(
      sum(bad),
      " value(s) of ",
      length(x),
      " are not > ",
      sprintf("%.9f", threshold),
      if (!is.null(info)) paste0(" [", info, "]") else "",
      ":\n",
      paste(details, collapse = "\n")
    ))
  }

  testthat::pass()
}
