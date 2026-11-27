# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Checks that the most recent provenance step matches expectations.
#'
expect_provenance_step <- function(x, step, arguments = list()) {
  n <- length(provenance(x))

  if (n == 0) {
    testthat::fail("Provenance is empty. No steps have been recorded.")
  }

  last <- provenance(x)[[n]]

  testthat::expect_equal(
    object = last$step,
    expected = step,
    label = sprintf("provenance step name (position %d)", n)
  )

  # We use expect_identical here because we want to be strict about the actual
  # arguments that were passed. I.e., 1L will be different from 1.
  testthat::expect_identical(
    object = last$arguments,
    expected = arguments,
    label = sprintf("provenance arguments (position %d)", n)
  )
}
