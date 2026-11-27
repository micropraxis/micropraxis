# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Expect equality while ignoring selected attributes
#'
#' Removes the specified attributes from `actual` and `expected` before
#' comparing them with `expect_equal()`.
#'
#' @param object An object to compare.
#' @param expected An object to compare against.
#' @param attributes Character vector of attribute names to ignore, such as
#'   `"micropraxis_provenance"`.
#' @param ... Additional arguments passed to `expect_equal()`.
expect_equal_ignoring <- function(object, expected, attributes, ...) {
  for (name in attributes) {
    attr(object, name) <- NULL
    attr(expected, name) <- NULL
  }
  expect_equal(object, expected, ...)
}
