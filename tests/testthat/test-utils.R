# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

test_that("columns_with_na returns correct columns with NA", {
  df <- data.frame(a = c(1, 2, NA), b = 1:3, c = c(NA, 3, 4))
  expect_equal(columns_with_na_values(df), c("a", "c"))
})

test_that("columns_with_na returns empty vector for no NA", {
  df <- data.frame(a = 1:3, b = 1:3, c = 1:3)
  expect_equal(columns_with_na_values(df), character(0))
})

describe("do_p_value", {
  it("includes the observed statistic in the finite permutation correction", {
    expect_equal(
      object = do_p_value(f_value = 10, f_null = c(1, 2, 3)),
      expected = 1 / 4
    )
  })

  it("counts null statistics at least as large as the observed statistic", {
    expect_equal(
      object = do_p_value(f_value = 2, f_null = c(1, 2, 3)),
      expected = 3 / 4
    )
  })
})

describe("match_choice", {
  choices <- c("first", "second")

  it("resolves the unsupplied default to the first choice", {
    expect_identical(
      object = match_choice(choices, choices, argument_name = "method"),
      expected = "first"
    )
  })

  it("returns a choice given exactly", {
    expect_identical(
      object = match_choice("second", choices, argument_name = "method"),
      expected = "second"
    )
  })

  it("rejects a unique prefix of a choice", {
    expect_error(
      match_choice("sec", choices, argument_name = "method"),
      class = "micropraxis_assertion_error"
    )
  })

  it("rejects a value that differs only in case", {
    expect_error(
      match_choice("Second", choices, argument_name = "method"),
      class = "micropraxis_assertion_error"
    )
  })

  it("rejects more than one value", {
    expect_error(
      match_choice(c("second", "first"), choices, argument_name = "method"),
      class = "micropraxis_assertion_error"
    )
  })

  it("rejects NA", {
    expect_error(
      match_choice(NA_character_, choices, argument_name = "method"),
      class = "micropraxis_assertion_error"
    )
  })

  it("rejects a non-character value", {
    expect_error(
      match_choice(1, choices, argument_name = "method"),
      class = "micropraxis_assertion_error"
    )
  })

  it("names the argument and lists the choices in the error message", {
    expect_error(
      match_choice("third", choices, argument_name = "method"),
      regexp = '`method` must be one of "first", "second"',
      fixed = TRUE
    )
  })
})

describe("all_zeroish", {
  it("accepts numeric zeros and values within the default tolerance", {
    expect_true(object = all_zeroish(c(0, 0, 0)))
    expect_true(object = all_zeroish(c(0, 1e-9, -1e-9)))
  })

  it("rejects values outside the default tolerance", {
    expect_false(object = all_zeroish(c(0, 1e-6)))
  })

  it("coerces logical and character representations of zero", {
    expect_true(object = all_zeroish(c(FALSE, FALSE)))
    expect_true(object = all_zeroish(c("0", " 0 ")))
  })

  it("rejects non-missing values that fail numeric parsing", {
    expect_false(object = all_zeroish(c("0", "not a number")))
    expect_false(object = all_zeroish(""))
  })

  it("does not treat missing values as zero", {
    expect_false(object = all_zeroish(NA_real_))
    expect_false(object = all_zeroish(c(0, NA_real_)))
    expect_false(object = all_zeroish(NA_character_))
  })

  it("rejects non-finite numeric values", {
    expect_false(object = all_zeroish(c(NaN, Inf, -Inf)))
  })

  it("handles an empty vector and ignores attributes", {
    expect_true(object = all_zeroish(numeric(0)))
    expect_true(object = all_zeroish(c(first = 0, second = 0)))
  })

  it("uses numeric coercion directly for factors", {
    expect_false(object = all_zeroish(factor("0")))
  })
})

describe("zero_count_features and zero_count_samples", {
  it("handles a matrix with one row", {
    x <- matrix(c(0, 1, 0), nrow = 1L)

    expect_equal(object = zero_count_features(x), expected = c(1, 3))
    expect_equal(object = zero_count_samples(x), expected = integer(0))
  })

  it("handles a matrix with one column", {
    x <- matrix(c(0, 1, 0), ncol = 1)

    expect_equal(object = zero_count_features(x), expected = integer(0))
    expect_equal(object = zero_count_samples(x), expected = c(1, 3))
  })

  it("handles a one-by-one matrix", {
    zero <- matrix(0, nrow = 1, ncol = 1)
    nonzero <- matrix(1, nrow = 1, ncol = 1)

    expect_equal(object = zero_count_features(zero), expected = 1)
    expect_equal(object = zero_count_samples(zero), expected = 1)
    expect_equal(object = zero_count_features(nonzero), expected = integer(0))
    expect_equal(object = zero_count_samples(nonzero), expected = integer(0))
  })

  it("counts zero features and samples in a normal matrix", {
    x <- matrix(
      # fmt: skip
      c(
        # feature 1
        0, 1, 0, 3,
        # feature 2
        0, 0, 0, 4,
        # feature 3
        0, 2, 0, 5,
        # feature 4
        0, 0, 0, 0
      ),
      nrow = 4,
      ncol = 4
    )

    expect_equal(object = zero_count_features(x), expected = 4)
    expect_equal(object = zero_count_samples(x), expected = c(1, 3))
  })
})
