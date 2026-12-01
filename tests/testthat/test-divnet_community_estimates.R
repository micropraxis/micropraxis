# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

basic_divnet_start_data <- function() {
  micropraxis(counts = test_counts(), sample_data = test_sample_data())
}

run_divnet_community_estimates <- function(x, covariates) {
  suppressMessages(divnet_community_estimates(
    x,
    covariates,
    base_feature_index = 1,
    expectation_maximization_iterations = 6,
    monte_carlo_iterations = 500,
    step_size = 0.01,
    zero_replacement_value = 0.5,
    bootstrap_count = 5
  ))
}

# State Guards

test_that("divnet_community_estimates throws state_error when data is not counts", {
  # There are other types of data than transformed, but use CLR for this
  # one test.
  x <- test_dataset_clr()

  expect_error(
    run_divnet_community_estimates(x, ~group),
    class = "micropraxis_state_error"
  )
})

# DivNet needs the "raw" counts since it uses them in calculations.
test_that("divnet_community_estimates throws state_error on counts with zeros replaced", {
  x <- basic_divnet_start_data() |>
    replace_zeros_constant(zero_replacement_value = 0.5)

  expect_error(
    run_divnet_community_estimates(x, ~group),
    class = "micropraxis_state_error"
  )
})


# Output Structure

test_that("divnet_community_estimates returns an object with correct class hierarchy", {
  result <- basic_divnet_start_data() |> run_divnet_community_estimates(~group)

  expect_s3_class(result, "micropraxis_community_estimates")
  expect_s3_class(result, "micropraxis")
})

# Every list element is a public field, so changing these names is a versioned
# change and must be deliberate.
describe("divnet community estimates fields", {
  it("are exactly community_estimate, replicates, and sample_data", {
    result <- basic_divnet_start_data() |>
      run_divnet_community_estimates(~group)

    expect_named(
      object = unclass(result),
      expected = c("community_estimate", "replicates", "sample_data")
    )
  })
})

test_that("it stores the data type", {
  result <- basic_divnet_start_data() |> run_divnet_community_estimates(~group)

  expect_identical(object = data_type(result), expected = "proportions")
})

test_that("it stores the sample IDs", {
  x <- basic_divnet_start_data()

  result <- x |> run_divnet_community_estimates(~group)

  expect_identical(object = sample_ids(result), expected = sample_ids(x))
})

test_that("it stores the feature IDs", {
  x <- basic_divnet_start_data()

  result <- x |> run_divnet_community_estimates(~group)

  expect_identical(object = feature_ids(result), expected = feature_ids(x))
})

test_that("it stores the sample data", {
  x <- basic_divnet_start_data()

  result <- x |> run_divnet_community_estimates(~group)

  expect_equal(result$sample_data, x$sample_data)
})

# The validators don't check that values match the data type, so this is what
# guards the "proportions" label that clr() and shannon() rely on.
describe("divnet community estimates values", {
  it("are non-negative in the estimate and every replicate", {
    result <- basic_divnet_start_data() |>
      run_divnet_community_estimates(~group)
    all_estimates <- c(list(result$community_estimate), result$replicates)

    expect_true(all(vapply(
      all_estimates,
      function(estimate) all(estimate >= 0),
      FUN.VALUE = logical(1L)
    )))
  })

  it("have rows summing to 1 in the estimate and every replicate", {
    result <- basic_divnet_start_data() |>
      run_divnet_community_estimates(~group)
    all_estimates <- c(list(result$community_estimate), result$replicates)

    expect_equal(
      object = unlist(lapply(all_estimates, rowSums), use.names = FALSE),
      expected = rep(
        1,
        times = length(all_estimates) * nrow(result$community_estimate)
      )
    )
  })
})


# Provenance

test_that("divnet_community_estimates extends the source dataset provenance chain", {
  # Zero prior steps are recorded in the dataset before calling the function, so the
  # result's provenance must have length 1 and be only the aitchison_distance
  # step.

  x <- basic_divnet_start_data()
  result <- suppressMessages(
    divnet_community_estimates(
      x,
      covariates = ~group,
      base_feature_index = 1,
      expectation_maximization_iterations = 6,
      monte_carlo_iterations = 500,
      step_size = 0.01,
      zero_replacement_value = 0.5,
      bootstrap_count = 5
    )
  )

  expect_length(provenance(result), 2)
  expect_provenance_step(
    result,
    step = "divnet_community_estimates",
    arguments = list(
      covariates = ~group,
      base_feature_index = 1,
      expectation_maximization_iterations = 6,
      monte_carlo_iterations = 500,
      step_size = 0.01,
      zero_replacement_value = 0.5,
      bootstrap_count = 5
    )
  )
})

describe("covariates validation", {
  it("rejects a value that is not a formula", {
    expect_error(
      run_divnet_community_estimates(basic_divnet_start_data(), "group"),
      class = "micropraxis_argument_error"
    )
  })

  it("rejects a two-sided formula", {
    expect_error(
      run_divnet_community_estimates(basic_divnet_start_data(), y ~ group),
      class = "micropraxis_argument_error"
    )
  })

  it("rejects variables missing from the sample data", {
    # Without the check, model.matrix() would quietly use this local object
    # in place of a sample data column.
    site <- c("a", "b")

    expect_error(
      run_divnet_community_estimates(basic_divnet_start_data(), ~site),
      class = "micropraxis_argument_error"
    )
  })

  it("rejects variables with NA values", {
    sample_data <- test_sample_data()
    sample_data$group[[2]] <- NA
    x <- micropraxis(counts = test_counts(), sample_data = sample_data)

    expect_error(
      run_divnet_community_estimates(x, ~group),
      class = "micropraxis_argument_error"
    )
  })

  it("rejects a formula with no terms", {
    expect_error(
      run_divnet_community_estimates(basic_divnet_start_data(), ~0),
      class = "micropraxis_argument_error"
    )
  })

  it("rejects an intercept only formula", {
    expect_error(
      run_divnet_community_estimates(basic_divnet_start_data(), ~1),
      class = "micropraxis_argument_error"
    )
  })

  it("rejects a formula without an intercept", {
    expect_error(
      run_divnet_community_estimates(basic_divnet_start_data(), ~ group - 1),
      class = "micropraxis_argument_error"
    )
  })
})

# Burn-in is derived as half of each iteration count, so the counts must split
# evenly.
describe("iteration count validation", {
  it("rejects an odd expectation_maximization_iterations", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 1,
        expectation_maximization_iterations = 5,
        monte_carlo_iterations = 500,
        step_size = 0.01,
        zero_replacement_value = 0.5,
        bootstrap_count = 5
      ),
      regexp = "`expectation_maximization_iterations` must be an even",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects an odd monte_carlo_iterations", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 1,
        expectation_maximization_iterations = 6,
        monte_carlo_iterations = 501,
        step_size = 0.01,
        zero_replacement_value = 0.5,
        bootstrap_count = 5
      ),
      regexp = "`monte_carlo_iterations` must be an even whole number",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects zero iterations, which leave no burn-in", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 1,
        expectation_maximization_iterations = 0,
        monte_carlo_iterations = 500,
        step_size = 0.01,
        zero_replacement_value = 0.5,
        bootstrap_count = 5
      ),
      regexp = "`expectation_maximization_iterations` must be an even",
      class = "micropraxis_argument_error"
    )
  })
})

describe("base_feature_index validation", {
  it("rejects a fractional index rather than truncating it", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 1.5,
        expectation_maximization_iterations = 6,
        monte_carlo_iterations = 500,
        step_size = 0.01,
        zero_replacement_value = 0.5,
        bootstrap_count = 5
      ),
      regexp = "`base_feature_index` must be a whole number between 1 and",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects an index of 0", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 0,
        expectation_maximization_iterations = 6,
        monte_carlo_iterations = 500,
        step_size = 0.01,
        zero_replacement_value = 0.5,
        bootstrap_count = 5
      ),
      regexp = "`base_feature_index` must be a whole number between 1 and",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects an index past the last feature, naming the public argument", {
    error <- expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 4,
        expectation_maximization_iterations = 6,
        monte_carlo_iterations = 500,
        step_size = 0.01,
        zero_replacement_value = 0.5,
        bootstrap_count = 5
      ),
      regexp = "`base_feature_index` must be a whole number between 1 and",
      class = "micropraxis_argument_error"
    )

    expect_identical(
      object = error$call[[1]],
      expected = quote(divnet_community_estimates)
    )
  })

  it("accepts the last feature", {
    result <- suppressMessages(divnet_community_estimates(
      basic_divnet_start_data(),
      covariates = ~group,
      base_feature_index = 3,
      expectation_maximization_iterations = 6,
      monte_carlo_iterations = 500,
      step_size = 0.01,
      zero_replacement_value = 0.5,
      bootstrap_count = 2
    ))

    expect_s3_class(
      object = result,
      class = "micropraxis_divnet_community_estimates"
    )
  })
})

describe("step_size validation", {
  it("rejects a step size of 0", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 1,
        expectation_maximization_iterations = 6,
        monte_carlo_iterations = 500,
        step_size = 0,
        zero_replacement_value = 0.5,
        bootstrap_count = 5
      ),
      regexp = "`step_size` must be a single positive finite number",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects a missing value", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 1,
        expectation_maximization_iterations = 6,
        monte_carlo_iterations = 500,
        step_size = NA_real_,
        zero_replacement_value = 0.5,
        bootstrap_count = 5
      ),
      regexp = "`step_size` must be a single positive finite number",
      class = "micropraxis_argument_error"
    )
  })
})

describe("zero_replacement_value validation", {
  it("rejects a negative value", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 1,
        expectation_maximization_iterations = 6,
        monte_carlo_iterations = 500,
        step_size = 0.01,
        zero_replacement_value = -0.5,
        bootstrap_count = 5
      ),
      regexp = "`zero_replacement_value` must be a single positive finite",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects TRUE rather than treating it as 1", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 1,
        expectation_maximization_iterations = 6,
        monte_carlo_iterations = 500,
        step_size = 0.01,
        zero_replacement_value = TRUE,
        bootstrap_count = 5
      ),
      regexp = "`zero_replacement_value` must be a single positive finite",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects more than one value", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 1,
        expectation_maximization_iterations = 6,
        monte_carlo_iterations = 500,
        step_size = 0.01,
        zero_replacement_value = c(0.5, 1),
        bootstrap_count = 5
      ),
      regexp = "`zero_replacement_value` must be a single positive finite",
      class = "micropraxis_argument_error"
    )
  })
})

describe("bootstrap_count validation", {
  it("rejects zero replicates", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 1,
        expectation_maximization_iterations = 6,
        monte_carlo_iterations = 500,
        step_size = 0.01,
        zero_replacement_value = 0.5,
        bootstrap_count = 0
      ),
      regexp = "`bootstrap_count` must be a whole number of at least 2",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects a single replicate, which leaves no variance to estimate", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 1,
        expectation_maximization_iterations = 6,
        monte_carlo_iterations = 500,
        step_size = 0.01,
        zero_replacement_value = 0.5,
        bootstrap_count = 1
      ),
      regexp = "`bootstrap_count` must be a whole number of at least 2",
      class = "micropraxis_argument_error"
    )
  })

  it("rejects a fractional count", {
    expect_error(
      divnet_community_estimates(
        basic_divnet_start_data(),
        covariates = ~group,
        base_feature_index = 1,
        expectation_maximization_iterations = 6,
        monte_carlo_iterations = 500,
        step_size = 0.01,
        zero_replacement_value = 0.5,
        bootstrap_count = 2.5
      ),
      regexp = "`bootstrap_count` must be a whole number of at least 2",
      class = "micropraxis_argument_error"
    )
  })
})

describe("weird-ish inputs", {
  it("rejects a dataset with only one sample", {
    x <- basic_divnet_start_data() |> select_samples("sample_1")

    expect_error(
      run_divnet_community_estimates(x, ~group),
      regexp = "divnet_community_estimates requires at least two samples",
      class = "micropraxis_argument_error"
    )
  })

  test_that("divnet_community_estimates requires a dataset", {
    x <- test_counts()

    expect_error(
      run_divnet_community_estimates(x, ~group),
      class = "micropraxis_dispatch_error"
    )
  })

  it("throws dispatch error if input data class isn't a micropraxis dataset", {
    x <- basic_divnet_start_data() |> run_divnet_community_estimates(~group)

    expect_error(
      run_divnet_community_estimates(x, ~group),
      class = "micropraxis_dispatch_error"
    )
  })
})

# Reference test (for checking reproducibility commitments): pins the output for
# a fixed input and seed, and the number and order of random draws through the
# next runif(1). A change here will needs a major bump.
#
# Outputs were computed manually. They're inline as magic numbers b/c we are
# pinning the results.
describe("reference output", {
  it("matches the pinned values for a fixed seed", {
    counts <- matrix(
      # fmt: skip
      c(
        12, 30, 5,
        9, 25, 7,
        40, 10, 22,
        35, 14, 18
      ),
      nrow = 4,
      byrow = TRUE,
      dimnames = list(paste0("sample_", 1:4), paste0("asv_", 1:3))
    )
    sample_data <- data.frame(
      group = rep(c("a", "b"), each = 2),
      row.names = rownames(counts)
    )
    x <- micropraxis(counts = counts, sample_data = sample_data)

    set.seed(1)
    result <- suppressMessages(divnet_community_estimates(
      x,
      covariates = ~group,
      base_feature_index = 1,
      expectation_maximization_iterations = 4,
      monte_carlo_iterations = 4,
      step_size = 0.01,
      zero_replacement_value = 0.5,
      bootstrap_count = 2
    ))
    next_draw <- runif(1)

    # Samples in the same group share covariates, so they share estimates.
    estimates <- function(group_a, group_b) {
      matrix(
        c(group_a, group_a, group_b, group_b),
        nrow = 4,
        byrow = TRUE,
        dimnames = list(paste0("sample_", 1:4), paste0("asv_", 1:3))
      )
    }

    expect_equal(
      object = result$community_estimate,
      expected = estimates(
        c(0.2390837644, 0.6239708146, 0.1369454210),
        c(0.5409190309, 0.1703759304, 0.2887050387)
      ),
      tolerance = 1e-6
    )
    expect_equal(
      object = result$replicates,
      expected = list(
        estimates(
          c(0.2310530808, 0.6039414079, 0.1650055113),
          c(0.5818315243, 0.1722100047, 0.2459584710)
        ),
        estimates(
          c(0.2380492990, 0.6402976310, 0.1216530701),
          c(0.6140280168, 0.1921009544, 0.1938710289)
        )
      ),
      tolerance = 1e-6
    )
    expect_identical(object = next_draw, expected = 0.99477050942368805)
  })
})
