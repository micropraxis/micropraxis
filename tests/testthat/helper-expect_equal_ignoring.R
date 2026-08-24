# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Expect equality while ignoring selected fields
#'
#' Removes the specified fields from `actual` and `expected` before comparing
#' them with `expect_equal()`.
#'
#' @param object An object to compare.
#' @param expected An object to compare against.
#' @param fields Character vector of field names to ignore.
#' @param ... Additional arguments passed to `expect_equal()`.
expect_equal_ignoring <- function(object, expected, fields, ...) {
  object[fields] <- NULL
  expected[fields] <- NULL
  expect_equal(object, expected, ...)
}
