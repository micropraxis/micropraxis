# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Class hierarchy ------------------------------------------------------------

test_that("new_assertion_error produces correct class hierarchy", {
  e <- new_assertion_error("bad arg")

  expect_s3_class(e, "micropraxis_assertion_error")
  expect_s3_class(e, "micropraxis_error")
  expect_s3_class(e, "error")
  expect_s3_class(e, "condition")
  expect_s3_class(e, "micropraxis")
})

test_that("new_state_error produces correct class hierarchy", {
  e <- new_state_error("wrong state", current = "counts", expected = "clr")

  expect_s3_class(e, "micropraxis_state_error")
  expect_s3_class(e, "micropraxis_error")
  expect_s3_class(e, "error")
  expect_s3_class(e, "condition")
  expect_s3_class(e, "micropraxis")
})

test_that("new_internal_error produces correct class hierarchy", {
  e <- new_internal_error("invariant violated")

  expect_s3_class(e, "micropraxis_internal_error")
  expect_s3_class(e, "micropraxis_error")
  expect_s3_class(e, "error")
  expect_s3_class(e, "condition")
  expect_s3_class(e, "micropraxis")
})

test_that("new_dispatch_error produces correct class hierarchy", {
  e <- new_dispatch_error("bad type", generic = "foo", actual_class = "bar")

  expect_s3_class(e, "micropraxis_dispatch_error")
  expect_s3_class(e, "micropraxis_error")
  expect_s3_class(e, "error")
  expect_s3_class(e, "condition")
  expect_s3_class(e, "micropraxis")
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
  ctx <- list(fn = "audit_mpd", slot = "counts")
  e <- new_internal_error("invariant violated", context = ctx)

  expect_identical(e$context, ctx)
})


test_that("new_dispatch_error carries generic and actual_class fields", {
  e <- new_dispatch_error(
    "bad type",
    generic = "aitchison_distance",
    actual_class = c("micropraxis_mpd", "micropraxis")
  )

  expect_identical(e$generic, "aitchison_distance")
  expect_identical(e$actual_class, c("micropraxis_mpd", "micropraxis"))
})

# stop_* wrappers throw the correct class ------------------------------------

test_that("stop_assertion throws assertion_error", {
  expect_error(stop_assertion("bad"), class = "micropraxis_assertion_error")
})

test_that("stop_state throws state_error", {
  expect_error(
    stop_state("wrong state", current = "counts", expected = "clr"),
    class = "micropraxis_state_error"
  )
})

test_that("stop_internal throws internal_error", {
  expect_error(stop_internal("bug"), class = "micropraxis_internal_error")
})

test_that("stop_dispatch throws dispatch_error", {
  expect_error(
    stop_dispatch("foo", "bar"),
    class = "micropraxis_dispatch_error"
  )
})

test_that("stop_dispatch message names the generic and class", {
  expect_error(
    stop_dispatch("aitchison_distance", c("micropraxis_mpd", "micropraxis")),
    regexp = "`aitchison_distance\\(\\)`.*micropraxis_mpd, micropraxis",
    class = "micropraxis_dispatch_error"
  )
})

# All errors are catchable as micropraxis_error -------------------------------

test_that("assertion_error is catchable as micropraxis_error", {
  expect_error(stop_assertion("bad"), class = "micropraxis_error")
})

test_that("state_error is catchable as micropraxis_error", {
  expect_error(
    stop_state("wrong state", current = "a", expected = "b"),
    class = "micropraxis_error"
  )
})

test_that("internal_error is catchable as micropraxis_error", {
  expect_error(stop_internal("bug"), class = "micropraxis_error")
})

test_that("dispatch_error is catchable as micropraxis_error", {
  expect_error(stop_dispatch("foo", "bar"), class = "micropraxis_error")
})
