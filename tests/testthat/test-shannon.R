# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Helper: create a basic divnet-style community_estimates for use across tests.
make_ce <- function() {
  counts <- matrix(
    c(2, 2, 0, 4, 2, 2),
    byrow = TRUE,
    nrow = 2,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )
  new_divnet_community_estimates(
    community_estimate = counts_to_proportions(counts),
    replicates = lapply(1:4, function(x) counts_to_proportions(counts + x)),
    data_type = "proportions",
    sample_ids = rownames(counts),
    feature_ids = colnames(counts),
    sample_data = data.frame(row.names = rownames(counts)),
    provenance = new_provenance()
  )
}

# State guards ---------------------------------------------------------------

describe("handling good and bad state", {
  it("throws state_error when community estimates are CLR-transformed", {
    x <- make_clr_community_estimates("divnet")

    expect_error(
      object = shannon(x, log_base = 2),
      class = "micropraxis_state_error"
    )
  })

  it("throws state_error when a micropraxis object is CLR-transformed", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_constant(zero_replacement_value = 0.5) |>
      clr(log_base = 2)

    expect_error(
      object = shannon(x, log_base = 2),
      class = "micropraxis_state_error"
    )
  })

  it("throws if a micropraxis object is invalid", {
    x <- micropraxis(counts = test_counts())
    x$counts[1, 1] <- NA_real_

    expect_error(
      object = shannon(x, log_base = 2),
      class = "micropraxis_argument_error"
    )
  })
})

# Argument validation --------------------------------------------------------

describe("validating base", {
  describe("when run on micropraxis objects", {
    it("rejects a base of 1, for which the logarithm is undefined", {
      x <- micropraxis(counts = test_counts())

      expect_error(
        object = shannon(x, log_base = 1),
        regexp = "finite positive number other than 1",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects a base that is not a single number", {
      x <- micropraxis(counts = test_counts())

      expect_error(
        object = shannon(x, log_base = c(2, 10)),
        regexp = "finite positive number other than 1",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects a logical base rather than taking TRUE as 1", {
      x <- micropraxis(counts = test_counts())

      expect_error(
        object = shannon(x, log_base = TRUE),
        regexp = "finite positive number other than 1",
        class = "micropraxis_argument_error"
      )
    })
  })

  describe("when run on community estimates", {
    it("rejects a base of 1, for which the logarithm is undefined", {
      expect_error(
        object = shannon(make_ce(), log_base = 1),
        regexp = "finite positive number other than 1",
        class = "micropraxis_argument_error"
      )
    })
  })
})

# Output structure -----------------------------------------------------------

describe("output structure", {
  describe("when run on micropraxis objects", {
    x <- micropraxis(counts = test_counts())
    result <- shannon(x, log_base = 2)

    it("returns an alpha object", {
      expect_s3_class(result, "micropraxis_alpha")
      expect_s3_class(result, "micropraxis")
    })

    it("sets method to shannon", {
      expect_identical(object = result$method, expected = "shannon")
    })

    it("names values with sample IDs", {
      expect_identical(object = names(result$values), expected = sample_ids(x))
    })

    # Every list element is a public field, so changing these names is a
    # versioned change and must be deliberate.
    it("has exactly the fields values and method", {
      expect_named(object = unclass(result), expected = c("values", "method"))
    })
  })

  describe("when run on quantified community estimates", {
    result <- shannon(make_ce(), log_base = 2)

    it("returns a quantified alpha subtype", {
      expect_s3_class(result, "micropraxis_quantified_alpha")
      expect_s3_class(result, "micropraxis_alpha")
      expect_s3_class(result, "micropraxis")
    })

    it("has exactly the fields values, method, and variances", {
      expect_named(
        object = unclass(result),
        expected = c("values", "method", "variances")
      )
    })
  })
})

test_that("shannon sets method to 'shannon'", {
  result <- shannon(make_ce(), log_base = 2)

  expect_identical(result$method, "shannon")
})

test_that("shannon values are named with sample IDs", {
  ce <- make_ce()
  result <- shannon(ce, log_base = 2)

  expect_identical(names(result$values), sample_ids(ce))
})

test_that("shannon variances are named with sample IDs", {
  ce <- make_ce()
  result <- shannon(ce, log_base = 2)

  expect_identical(names(result$variances), sample_ids(ce))
})

test_that("shannon gives one value and one variance for a single sample", {
  # With one sample, the per-replicate values come back from sapply() as a
  # vector rather than a one-row matrix.
  counts <- matrix(
    c(4.0, 2.0, 2.0),
    nrow = 1,
    dimnames = list("sample_1", c("asv_1", "asv_2", "asv_3"))
  )
  ce <- new_divnet_community_estimates(
    community_estimate = counts_to_proportions(counts),
    replicates = lapply(1:4, function(x) {
      counts_to_proportions(counts + c(x, 0, 0))
    }),
    data_type = "proportions",
    sample_ids = "sample_1",
    feature_ids = c("asv_1", "asv_2", "asv_3"),
    sample_data = data.frame(row.names = "sample_1"),
    provenance = new_provenance()
  )

  result <- shannon(ce, log_base = 2)

  expect_equal(object = result$values, expected = c(sample_1 = 1.5))
  expect_length(result$variances, 1)
  expect_identical(object = names(result$variances), expected = "sample_1")
  expect_gt(result$variances[["sample_1"]], 0)
})

# Provenance -----------------------------------------------------------------

describe("provenance tracking for micropraxis objects", {
  it("extends the source provenance chain", {
    x <- micropraxis(counts = test_counts())

    result <- shannon(x, log_base = 2)

    expect_length(provenance(result), 2)
    expect_provenance_step(
      result,
      step = "shannon",
      arguments = list(log_base = 2)
    )
  })
})

describe("the call recorded in provenance", {
  it("is the call as written for a dataset", {
    result <- micropraxis(counts = test_counts()) |>
      shannon(log_base = 2)

    output <- capture.output(print(provenance(result)))

    expect_identical(
      object = output[length(output)],
      expected = "  shannon(log_base = 2) "
    )
  })

  it("is the call as written for divnet community estimates", {
    result <- micropraxis(
      counts = test_counts(),
      sample_data = test_sample_data()
    ) |>
      test_divnet_community_estimates(~group) |>
      shannon(log_base = 2)

    output <- capture.output(print(provenance(result)))

    expect_identical(
      object = output[length(output)],
      expected = "  shannon(log_base = 2) "
    )
  })
})

test_that("shannon extends the source community_estimates provenance chain", {
  # One prior step is recorded in the community_estimates before calling
  # shannon, so the result's provenance must have length 2 and end with the
  # shannon step. This catches the bug where a fresh provenance is created
  # instead of extending the existing chain.

  counts <- matrix(
    c(2, 2, 0, 4, 2, 2),
    byrow = TRUE,
    nrow = 2,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )
  ce <- new_divnet_community_estimates(
    community_estimate = counts_to_proportions(counts),
    replicates = lapply(1:4, function(x) counts_to_proportions(counts + x)),
    data_type = "proportions",
    sample_ids = rownames(counts),
    feature_ids = colnames(counts),
    sample_data = data.frame(row.names = rownames(counts)),
    provenance = new_provenance() |>
      append_step(step = "prior_step", arguments = list(), call = NULL)
  )

  result <- shannon(ce, log_base = 2)

  expect_length(provenance(result), 2)
  expect_provenance_step(
    result,
    step = "shannon",
    arguments = list(log_base = 2)
  )
})

# Correctness ----------------------------------------------------------------

describe("working with micropraxis objects", {
  it("computes entropy from counts", {
    counts <- matrix(
      c(2, 2, 0, 4, 2, 2),
      byrow = TRUE,
      nrow = 2,
      dimnames = list(
        c("sample_1", "sample_2"),
        c("asv_1", "asv_2", "asv_3")
      )
    )
    result <- micropraxis(counts = counts) |>
      shannon(log_base = 2)

    expect_equal(object = result$values[["sample_1"]], expected = 1)
    expect_equal(object = result$values[["sample_2"]], expected = 1.5)
  })

  it("honors the logarithm base", {
    counts <- matrix(
      c(1, 1, 1),
      nrow = 1,
      dimnames = list("sample_1", c("asv_1", "asv_2", "asv_3"))
    )

    result <- micropraxis(counts = counts) |>
      shannon(log_base = exp(1))

    expect_equal(object = result$values[["sample_1"]], expected = log(3))
  })
})

test_that("shannon is correct", {
  # sample_1: counts [2, 2, 0] -> proportions [0.5, 0.5] -> H = 1 bit
  # sample_2: counts [4, 2, 2] -> proportions [0.5, 0.25, 0.25] -> H = 1.5 bits
  counts <- matrix(
    c(
      # sample_1
      2,
      2,
      0.0,
      # sample_2
      4,
      2,
      2
    ),
    byrow = TRUE,
    nrow = 2,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )

  make_divnet_community_estimates <- function() {
    # Use internal function to directly construct data how we want it for the test
    new_divnet_community_estimates(
      community_estimate = counts_to_proportions(counts),
      replicates = lapply(1:4, function(x) {
        counts_to_proportions(counts + x)
      }),
      data_type = "proportions",
      sample_ids = rownames(counts),
      feature_ids = colnames(counts),
      sample_data = data.frame(row.names = rownames(counts)),
      provenance = new_provenance()
    )
  }

  test_that("shannon computes entropy correctly (base 2) for divnet style estimates", {
    ce <- make_divnet_community_estimates()

    result <- shannon(ce, log_base = 2)

    expect_equal(object = result$values[["sample_1"]], expected = 1)
    expect_equal(object = result$values[["sample_2"]], expected = 1.5)

    # Basically this, but calculated by hand
    # sapply(1:4, function(x) shannon(counts + x, log_base = 2)) |>
    #   apply(1, var, na.rm = TRUE)
    expect_equal(
      object = result$variances[["sample_1"]],
      expected = 0.002530525,
      tolerance = 0.00001
    )
    expect_equal(
      object = result$variances[["sample_2"]],
      expected = 0.000190256,
      tolerance = 0.00001
    )
  })
})

test_that("shannon excludes zeros from entropy calculation", {
  # sample with one non-zero proportion has H = 0 regardless of zero proportions
  zero_counts <- matrix(
    c(4.0, 0.0, 0.0),
    nrow = 1,
    dimnames = list("sample_1", c("asv_1", "asv_2", "asv_3"))
  )
  ce <- new_divnet_community_estimates(
    community_estimate = counts_to_proportions(zero_counts),
    replicates = lapply(1:4, function(x) {
      counts_to_proportions(zero_counts + x)
    }),
    data_type = "proportions",
    sample_ids = "sample_1",
    feature_ids = c("asv_1", "asv_2", "asv_3"),
    sample_data = data.frame(row.names = "sample_1"),
    provenance = new_provenance()
  )

  result <- shannon(ce, log_base = 2)

  expect_equal(object = result$values[["sample_1"]], expected = 0)
})

# NA handling ----------------------------------------------------------------

test_that("shannon fails if user has corrupted the community_estimates object", {
  ce <- make_ce()
  # User does something naughty
  ce$community_estimate[1, 2] <- NA

  # Shannon errors out because we have invalidated the community_estimates object
  expect_error(shannon(ce, log_base = 2), class = "micropraxis_argument_error")
})

describe("plotting", {
  it("can be plotted", {
    result <- make_ce() |> shannon(log_base = 2)

    expect_no_error(plot(result))

    plot_file <- file.path(test_path(), "Rplots.pdf")
    file.remove(plot_file)
  })
})

describe("errors from shannon()", {
  it("name shannon() as the call", {
    x <- micropraxis(counts = test_counts())

    error <- expect_error(
      shannon(x, log_base = 1),
      class = "micropraxis_argument_error"
    )

    expect_identical(object = error$call[[1]], expected = quote(shannon))
  })
})
