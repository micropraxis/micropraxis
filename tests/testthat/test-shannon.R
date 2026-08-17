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
    sample_data = NULL,
    provenance = new_provenance()
  )
}

# State guards ---------------------------------------------------------------

describe("handling good and bad state", {
  it("throws state_error when community estimates are CLR-transformed", {
    x <- make_clr_community_estimates("divnet")

    expect_error(
      object = shannon(x, base = 2),
      class = "micropraxis_state_error"
    )
  })

  it("throws state_error when a micropraxis object is CLR-transformed", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_pseudocount(value = 0.5) |>
      clr(base = 2)

    expect_error(
      object = shannon(x, base = 2),
      class = "micropraxis_state_error"
    )
  })

  it("throws if a micropraxis object is invalid", {
    x <- micropraxis(counts = test_counts())
    x$counts[1, 1] <- NA_real_

    expect_error(
      object = shannon(x, base = 2),
      class = "micropraxis_assertion_error"
    )
  })
})

# Output structure -----------------------------------------------------------

describe("output structure", {
  describe("when run on micropraxis objects", {
    x <- micropraxis(counts = test_counts())
    result <- shannon(x, base = 2)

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
  })

  describe("when run on quantified community estimates", {
    result <- shannon(make_ce(), base = 2)

    it("returns a quantified alpha subtype", {
      expect_s3_class(result, "micropraxis_quantified_alpha")
      expect_s3_class(result, "micropraxis_alpha")
      expect_s3_class(result, "micropraxis")
    })
  })
})

test_that("shannon sets method to 'shannon'", {
  result <- shannon(make_ce(), base = 2)

  expect_identical(result$method, "shannon")
})

test_that("shannon stores the input community_estimates object faithfully", {
  ce <- make_ce()
  result <- shannon(ce, base = 2)

  expect_identical(result$community_estimates, ce)
})

test_that("shannon values are named with sample IDs", {
  ce <- make_ce()
  result <- shannon(ce, base = 2)

  expect_identical(names(result$values), ce$sample_ids)
})

test_that("shannon variances are named with sample IDs", {
  ce <- make_ce()
  result <- shannon(ce, base = 2)

  expect_identical(names(result$variances), ce$sample_ids)
})

# Provenance -----------------------------------------------------------------

describe("provenance tracking for micropraxis objects", {
  it("extends the source provenance chain", {
    x <- micropraxis(counts = test_counts())

    result <- shannon(x, base = 2)

    expect_length(result$provenance, 2)
    expect_provenance_step(result, step = "shannon", args = list(base = 2))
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
    sample_data = NULL,
    provenance = new_provenance() |>
      append_step(step = "prior_step", args = list(), call = NULL)
  )

  result <- shannon(ce, base = 2)

  expect_length(result$provenance, 2)
  expect_provenance_step(result, step = "shannon", args = list(base = 2))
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
      shannon(base = 2)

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
      shannon(base = exp(1))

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
      sample_data = NULL,
      provenance = new_provenance()
    )
  }

  make_dirichlet_community_estimates <- function() {
    # Use internal function to directly construct data how we want it for the test
    new_dirichlet_community_estimates(
      community_estimate = counts_to_proportions(counts),
      replicates = lapply(1:4, function(x) {
        counts_to_proportions(counts + x)
      }),
      data_type = "proportions",
      sample_ids = rownames(counts),
      feature_ids = colnames(counts),
      sample_data = NULL,
      provenance = new_provenance()
    )
  }

  test_that("shannon computes entropy correctly (base 2) for divnet style estimates", {
    ce <- make_divnet_community_estimates()

    result <- shannon(ce, base = 2)

    expect_equal(object = result$values[["sample_1"]], expected = 1)
    expect_equal(object = result$values[["sample_2"]], expected = 1.5)

    # Basically this, but calculated by hand
    # sapply(1:4, function(x) shannon(counts + x, base = 2)) |>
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

  test_that("shannon computes entropy correctly (base 2) for dirichlet style estimates", {
    ce <- make_dirichlet_community_estimates()

    result <- shannon(ce, base = 2)

    # Basically this, but calculated by hand
    # sapply(1:4, function(x) do_shannon(counts + x, base = 2)) |>
    #   apply(1, mean, na.rm = TRUE)
    expect_equal(
      object = result$values[["sample_1"]],
      expected = 1.520151,
      tolerance = 0.00001
    )
    expect_equal(
      object = result$values[["sample_2"]],
      expected = 1.558186,
      tolerance = 0.00001
    )

    # Basically this, but calculated by hand
    # sapply(1:4, function(x) do_shannon(counts + x, base = 2)) |>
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
    sample_data = NULL,
    provenance = new_provenance()
  )

  result <- shannon(ce, base = 2)

  expect_equal(object = result$values[["sample_1"]], expected = 0)
})

# NA handling ----------------------------------------------------------------

test_that("shannon fails if user has corrupted the community_estimates object", {
  ce <- make_ce()
  # User does something naughty
  ce$community_estimate[1, 2] <- NA

  # Shannon errors out because we have invalidated the community_estimates object
  expect_error(shannon(ce, base = 2), class = "micropraxis_assertion_error")
})

describe("plotting", {
  it("can be plotted", {
    result <- make_ce() |> shannon(base = 2)

    expect_no_error(plot(result))

    plot_file <- file.path(test_path(), "Rplots.pdf")
    file.remove(plot_file)
  })
})
