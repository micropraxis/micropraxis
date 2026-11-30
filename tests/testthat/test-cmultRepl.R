# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("cmultRepl error and warning conditions", {
  it("throws when given negative values", {
    m <- matrix(c(-1, 2, 3, 4, 5, 6), nrow = 2, ncol = 3)
    expect_error(
      object = cmultRepl(m, label = 0, call = NULL),
      regexp = "negative values",
      class = "micropraxis_assertion_error"
    )
  })

  it("throws if data isn't a matrix with more than one row", {
    m <- matrix(1:4, nrow = 1, ncol = 4)
    expect_error(
      object = cmultRepl(m, label = 0, call = NULL),
      regexp = "data matrix",
      class = "micropraxis_assertion_error"
    )
  })

  it("throws if the zero label is not present in the dataset", {
    m <- matrix(1:12, nrow = 3, ncol = 4)
    expect_error(
      object = cmultRepl(m, label = 0, call = NULL),
      regexp = "was not found in the data set",
      class = "micropraxis_assertion_error"
    )
  })

  it("throws if zero values are present but the label is some non-zero value", {
    # Contains both the label value (99) and an unlabelled zero
    m <- matrix(
      c(0, 99, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12),
      nrow = 3,
      ncol = 4
    )
    expect_error(
      object = cmultRepl(m, label = 99, call = NULL),
      regexp = "not labelled as count zeros",
      class = "micropraxis_assertion_error"
    )
  })

  it("throws if it finds NA values, but NA is not the zero label", {
    # Contains the label (0) and also an NA that is not the label
    m <- matrix(
      c(0, NA, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12),
      nrow = 3,
      ncol = 4
    )
    expect_error(
      object = cmultRepl(m, label = 0, call = NULL),
      regexp = "NA values not labelled",
      class = "micropraxis_assertion_error"
    )
  })

  it("warns if the delta argument is passed in", {
    # One zero so the label check passes; the rest of the data is clean
    # enough for GBM to complete after the warning
    m <- matrix(
      c(0, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12),
      nrow = 3,
      ncol = 4
    )
    expect_warning(
      object = cmultRepl(
        m,
        label = 0,
        delta = 0.5,
        suppress.print = TRUE,
        call = NULL
      ),
      regexp = "deprecated",
      class = "micropraxis_warning"
    )
  })

  describe("delete mode", {
    it("throws if too many columns have > warning threshold of zeros", {
      # All 4 columns have 2/3 rows as zeros (67% > z.warning = 50%)
      # 4 flagged columns > ncol(X) - 2 = 2, so the function stops
      m <- matrix(
        # fmt: skip
        c(
          0, 0, 0, 0,
          0, 0, 0, 0,
          1, 1, 1, 1
        ),
        nrow = 3,
        ncol = 4,
        byrow = TRUE
      )
      expect_error(
        object = cmultRepl(
          m,
          label = 0,
          z.warning = 0.5,
          z.delete = TRUE,
          call = NULL
        ),
        regexp = "Almost all columns",
        class = "micropraxis_assertion_error"
      )
    })

    it("warns about columns having > warning threshold of zeros", {
      # Only column 1 has 2/3 zeros (67% > z.warning = 50%)
      # 1 flagged column <= ncol(X) - 2 = 2, so it warns and deletes
      # The remaining 3x3 matrix is zero-free, so GBM completes successfully
      m <- matrix(
        # fmt: skip
        c(
          0, 1, 2, 3,
          0, 2, 3, 4,
          1, 3, 4, 5
        ),
        nrow = 3,
        ncol = 4,
        byrow = TRUE
      )
      expect_warning(
        object = cmultRepl(
          m,
          label = 0,
          z.warning = 0.5,
          z.delete = TRUE,
          suppress.print = TRUE,
          call = NULL
        ),
        regexp = "deleted",
        class = "micropraxis_warning"
      )
    })

    it("throws if too many rows have > warning threshold of zeros", {
      # Rows 1-3 each have 2/3 zeros (67% > z.warning = 50%)
      # Columns each have exactly 2/4 zeros (50%, NOT strictly > 50%), so
      # the column check does not fire first
      # 3 flagged rows > nrow(X) - 2 = 2, so the function stops
      m <- matrix(
        # fmt: skip
        c(
          0, 0, 1,
          1, 0, 0,
          0, 1, 0,
          1, 1, 1
        ),
        nrow = 4,
        ncol = 3,
        byrow = TRUE
      )
      expect_error(
        object = cmultRepl(
          m,
          label = 0,
          z.warning = 0.5,
          z.delete = TRUE,
          call = NULL
        ),
        regexp = "Almost all rows",
        class = "micropraxis_assertion_error"
      )
    })

    it("warns about rows having > warning threshold of zeros", {
      # Only row 1 has 2/3 zeros (67% > z.warning = 50%)
      # 1 flagged row <= nrow(X) - 2 = 2, so it warns and deletes
      # The remaining 3x3 matrix is zero-free, so GBM completes successfully
      m <- matrix(
        # fmt: skip
        c(
          0, 0, 1,
          1, 2, 3,
          2, 1, 3,
          3, 2, 1
        ),
        nrow = 4,
        ncol = 3,
        byrow = TRUE
      )
      expect_warning(
        object = cmultRepl(
          m,
          label = 0,
          z.warning = 0.5,
          z.delete = TRUE,
          suppress.print = TRUE,
          call = NULL
        ),
        regexp = "deleted",
        class = "micropraxis_warning"
      )
    })
  })

  describe("not delete mode", {
    it("warns about columns having > warning threshold of zeros", {
      # Column 1 has 3/5 zeros (60% > z.warning = 50%)
      # Column 1 still has 2 positives (rows 4-5), so the GBM leave-one-out
      # estimate stays positive and the function completes after warning
      m <- matrix(
        # fmt: skip
        c(
          0, 2, 3,
          0, 3, 2,
          0, 4, 1,
          5, 1, 4,
          3, 2, 5
        ),
        nrow = 5,
        ncol = 3,
        byrow = TRUE
      )
      expect_warning(
        object = cmultRepl(
          m,
          label = 0,
          z.warning = 0.5,
          z.delete = FALSE,
          suppress.print = TRUE,
          call = NULL
        ),
        regexp = "found",
        class = "micropraxis_warning"
      )
    })

    it("warns about rows having > warning threshold of zeros", {
      # Row 1 has 3/4 zeros (75% > z.warning = 50%)
      # Each column has only 1/5 zeros (20%), well under the threshold, so
      # the column check does not fire first
      m <- matrix(
        # fmt: skip
        c(
          0, 0, 0, 5,
          2, 3, 4, 5,
          3, 4, 5, 2,
          4, 5, 2, 3,
          5, 2, 3, 4
        ),
        nrow = 5,
        ncol = 4,
        byrow = TRUE
      )
      expect_warning(
        object = cmultRepl(
          m,
          label = 0,
          z.warning = 0.5,
          z.delete = FALSE,
          suppress.print = TRUE,
          call = NULL
        ),
        regexp = "found",
        class = "micropraxis_warning"
      )
    })
  })

  describe("bayesian methods", {
    it("throws if there is not enough info to compute t hyper-parameter", {
      # Column 1 has only one positive value (row 3); rows 1-2 are zeros.
      # The leave-one-out estimate for row 3 gives alpha[3, 1] = 0, which
      # forces t[3, 1] = 0 and triggers the stop.
      # z.warning = 9999 prevents the column-zero guard from deleting the
      # underpopulated column before GBM gets a chance to inspect it.
      m <- matrix(
        # fmt: skip
        c(
          0, 2, 3, 4,
          0, 3, 2, 1,
          5, 4, 4, 2
        ),
        nrow = 3,
        ncol = 4,
        byrow = TRUE
      )
      expect_error(
        object = cmultRepl(
          m,
          label = 0,
          method = "GBM",
          z.warning = 9999,
          call = NULL
        ),
        regexp = "hyper-parameter",
        class = "micropraxis_assertion_error"
      )
    })
  })
})
