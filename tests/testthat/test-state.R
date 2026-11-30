# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# assert_data_type -----------------------------------------------------------

test_that("assert_data_type passes when data_type is in allowed", {
  x <- micropraxis(counts = test_counts())
  expect_no_error(assert_data_type(x, allowed = "counts", call = quote(test())))
})

test_that("assert_data_type passes when data_type is one of several allowed", {
  x <- micropraxis(counts = test_counts())
  expect_no_error(
    assert_data_type(
      x,
      allowed = c("counts", "relative_abundance"),
      call = quote(test())
    )
  )
})

test_that("assert_data_type throws state_error when data_type not in allowed", {
  x <- micropraxis(counts = test_counts())

  expect_error(
    assert_data_type(x, allowed = "clr", call = quote(test_fn())),
    class = "micropraxis_state_error"
  )
})

test_that("assert_data_type state_error carries current and expected", {
  x <- micropraxis(counts = test_counts())

  err <- tryCatch(
    assert_data_type(x, allowed = c("clr", "relative_abundance"), call = quote(f())),
    micropraxis_state_error = function(e) e
  )

  expect_identical(err$current, "counts")
  expect_identical(err$expected, c("clr", "relative_abundance"))
})

# See how this is using internal_error...this is signaling that it should really
# never happen unless the user does something bad, like we are demonstrating
# here.
test_that("assert_data_type throws internal_error when data_type is NULL", {
  x <- micropraxis(counts = test_counts())
  state <- attr(x, "micropraxis_state", exact = TRUE)
  state$data_type <- NULL
  attr(x, "micropraxis_state") <- state

  expect_error(
    assert_data_type(x, allowed = "counts", call = quote(test())),
    class = "micropraxis_internal_error"
  )
})

# assert_zeros_absent --------------------------------------------------------

test_that("assert_zeros_absent passes when no zeros are present", {
  counts <- matrix(
    c(1.0, 2.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- micropraxis(counts = counts)
  expect_no_error(assert_zeros_absent(x, call = quote(test())))
})

test_that("assert_zeros_absent throws state_error when zeros are present", {
  counts <- matrix(
    c(1.0, 0.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- micropraxis(counts = counts)

  expect_error(
    assert_zeros_absent(x, call = quote(clr())),
    class = "micropraxis_state_error"
  )
})

# assert_zeros_present -------------------------------------------------------

test_that("assert_zeros_present passes when zeros are present", {
  counts <- matrix(
    c(1.0, 0.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- micropraxis(counts = counts)
  expect_no_error(assert_zeros_present(x, call = quote(test())))
})

test_that("assert_zeros_present throws state_error when zeros are absent", {
  counts <- matrix(
    c(1.0, 2.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- micropraxis(counts = counts)

  expect_error(
    assert_zeros_present(x, call = quote(replace_zeros_pseudocount())),
    class = "micropraxis_state_error"
  )
})

describe("state log base invariant", {
  default_state_object_with <- function(
    data_type = NULL,
    log_base = NULL,
    winsorized = FALSE,
    user_replaced_zeros = FALSE,
    grouped_by = NULL,
    features_grouped_by_taxonomy_level = NULL
  ) {
    new_state(
      data_type = data_type,
      log_base = log_base,
      winsorized = winsorized,
      user_replaced_zeros = user_replaced_zeros,
      grouped_by = grouped_by,
      features_grouped_by_taxonomy_level = features_grouped_by_taxonomy_level
    )
  }

  it("rejects CLR data types with NULL log base", {
    state <- default_state_object_with(data_type = "clr", log_base = NULL)

    expect_error(
      validate_state(state),
      class = "micropraxis_assertion_error"
    )
    expect_error(
      audit_state(state),
      class = "micropraxis_internal_error"
    )
  })

  it("summarizes malformed data types without a raw R error", {
    state <- default_state_object_with(data_type = NA_character_)

    expect_error(
      validate_state(state),
      regexp = "data_type must be one of",
      class = "micropraxis_assertion_error"
    )
    expect_error(
      audit_state(state),
      class = "micropraxis_internal_error"
    )
  })

  it("rejects CLR data types with invalid log base", {
    # see the test-clr test for this value
    invalid_bases <- list(NULL, NA_real_, Inf, 0, -2, 1, c(2, 10), "2", 2 + 1i)
    for (base in invalid_bases) {
      state <- default_state_object_with(data_type = "clr", log_base = base)
      expect_error(
        validate_state(state),
        class = "micropraxis_assertion_error"
      )
      expect_error(
        audit_state(state),
        class = "micropraxis_internal_error"
      )
    }
  })

  it("rejects counts data type with a non-null log base", {
    state <- default_state_object_with(data_type = "counts", log_base = 2)
    expect_error(
      validate_state(state),
      class = "micropraxis_assertion_error"
    )
    expect_error(
      audit_state(state),
      class = "micropraxis_internal_error"
    )
  })

  # Only community estimates hold proportions; no dataset step produces them.
  it("rejects the proportions data type", {
    state <- default_state_object_with(data_type = "proportions")
    expect_error(
      validate_state(state),
      regexp = "data_type must be one of",
      class = "micropraxis_assertion_error"
    )
    expect_error(
      audit_state(state),
      class = "micropraxis_internal_error"
    )
  })
})
