# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Class hierarchy ------------------------------------------------------------

test_that("new_assertion_error produces correct class hierarchy", {
  e <- new_assertion_error("bad arg")

  expect_s3_class(e, "assertion_error")
  expect_s3_class(e, "microverse_error")
  expect_s3_class(e, "error")
  expect_s3_class(e, "condition")
})

test_that("new_state_error produces correct class hierarchy", {
  e <- new_state_error("wrong state", current = "counts", expected = "clr")

  expect_s3_class(e, "state_error")
  expect_s3_class(e, "microverse_error")
  expect_s3_class(e, "error")
  expect_s3_class(e, "condition")
})

test_that("new_internal_error produces correct class hierarchy", {
  e <- new_internal_error("invariant violated")

  expect_s3_class(e, "internal_error")
  expect_s3_class(e, "microverse_error")
  expect_s3_class(e, "error")
  expect_s3_class(e, "condition")
})

# Structured fields ----------------------------------------------------------

test_that("new_state_error carries current and expected fields", {
  e <- new_state_error(
    "wrong state",
    current = "counts",
    expected = c("clr", "relative_abundance")
  )

  expect_identical(e$current, "counts")
  expect_identical(e$expected, c("clr", "relative_abundance"))
})

test_that("new_internal_error carries context field", {
  ctx <- list(fn = "audit_mvd", slot = "counts")
  e <- new_internal_error("invariant violated", context = ctx)

  expect_identical(e$context, ctx)
})

# stop_* wrappers throw the correct class ------------------------------------

test_that("stop_assertion throws assertion_error", {
  expect_error(stop_assertion("bad"), class = "assertion_error")
})

test_that("stop_state throws state_error", {
  expect_error(
    stop_state("wrong state", current = "counts", expected = "clr"),
    class = "state_error"
  )
})

test_that("stop_internal throws internal_error", {
  expect_error(stop_internal("bug"), class = "internal_error")
})

# All errors are catchable as microverse_error -------------------------------

test_that("assertion_error is catchable as microverse_error", {
  expect_error(stop_assertion("bad"), class = "microverse_error")
})

test_that("state_error is catchable as microverse_error", {
  expect_error(
    stop_state("wrong state", current = "a", expected = "b"),
    class = "microverse_error"
  )
})

test_that("internal_error is catchable as microverse_error", {
  expect_error(stop_internal("bug"), class = "microverse_error")
})
