# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

test_that("data_type setters work correctly", {
  x <- default_mpd()
  y <- x

  # Manually set it to something weird
  x$state$data_type <- "abcd"

  data_type(x) <- "counts"

  expect_equal(data_type(x), "counts")
  expect_null(data_type(y))
})
