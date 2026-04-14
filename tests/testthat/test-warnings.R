# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Class hierarchy ------------------------------------------------------------

test_that("new_microverse_warning produces correct class hierarchy", {
  w <- new_microverse_warning("something looks off")

  expect_s3_class(w, "microverse_warning")
  expect_s3_class(w, "warning")
  expect_s3_class(w, "condition")
})

# Structured fields ----------------------------------------------------------

test_that("new_microverse_warning carries context field", {
  ctx <- list(fn = "replace_zeros", slot = "counts")
  w <- new_microverse_warning("something looks off", context = ctx)

  expect_identical(w$context, ctx)
})

test_that("new_microverse_warning context defaults to NULL", {
  w <- new_microverse_warning("something looks off")

  expect_null(w$context)
})

test_that("new_microverse_warning carries message field", {
  w <- new_microverse_warning("something looks off")

  expect_identical(w$message, "something looks off")
})

# warn_* wrapper signals the correct class -----------------------------------

test_that("warn_microverse signals microverse_warning", {
  expect_warning(warn_microverse("heads up"), class = "microverse_warning")
})

# microverse_warning is catchable as warning ---------------------------------

test_that("microverse_warning is catchable as warning", {
  expect_warning(warn_microverse("heads up"), class = "warning")
})
