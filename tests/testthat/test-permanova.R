# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("permanova", {
  example_dataset <- micropraxis(
    counts = moving_pictures$counts[, 1:20],
    sample_data = moving_pictures$sample_data
  )

  it("fails to run on divnet community estimates", {
    x <- suppressMessages(divnet_community_estimates(
      example_dataset,
      covariates = ~body_site,
      base_feature_index = 1,
      expectation_maximization_iterations = 10,
      monte_carlo_iterations = 10,
      step_size = 0.01,
      zero_replacement_value = 0.5,
      bootstrap_count = 2
    ))

    x <- x |> clr(log_base = exp(1))

    testthat::expect_error(permanova(
      x,
      grouping_variable = "body_site",
      permutation_count = 3
    ))
  })

  it("has the correct class hierarchy when run on micropraxis objects", {
    result <- example_dataset |>
      replace_zeros_constant(0.5) |>
      clr(log_base = exp(1)) |>
      permanova(
        grouping_variable = "body_site",
        permutation_count = 3
      )

    expect_s3_class(result, "micropraxis_permanova")
    expect_s3_class(result, "micropraxis")
  })

  # Every list element is a public field, so changing these names is a
  # versioned change and must be deliberate.
  it("has exactly the documented fields", {
    result <- example_dataset |>
      replace_zeros_constant(0.5) |>
      clr(log_base = exp(1)) |>
      permanova(
        grouping_variable = "body_site",
        permutation_count = 3
      )

    expect_named(
      object = unclass(result),
      expected = c("f_value", "f_value_null_distribution", "p_value")
    )
  })

  # permanova used to build its metadata table with its own "Sample" column of
  # sample IDs, which a grouping variable of that name was grouped on instead.
  it("groups by a grouping variable named Sample", {
    sample_data <- example_dataset$sample_data
    sample_data$Sample <- sample_data$body_site
    x <- micropraxis(
      counts = example_dataset$counts,
      sample_data = sample_data
    ) |>
      replace_zeros_constant(0.5) |>
      clr(log_base = exp(1))

    by_sample <- permanova(
      x,
      grouping_variable = "Sample",
      permutation_count = 3
    )
    by_body_site <- permanova(
      x,
      grouping_variable = "body_site",
      permutation_count = 3
    )

    expect_equal(object = by_sample$f_value, expected = by_body_site$f_value)
  })

  # An unused level, as select_samples() can leave, used to count as an empty
  # group and make the F statistic NaN.
  it("ignores factor levels that no sample has", {
    sample_data <- example_dataset$sample_data
    sample_data$body_site_factor <- factor(
      sample_data$body_site,
      levels = c(unique(sample_data$body_site), "unused")
    )
    x <- micropraxis(
      counts = example_dataset$counts,
      sample_data = sample_data
    ) |>
      replace_zeros_constant(0.5) |>
      clr(log_base = exp(1))

    by_factor <- permanova(
      x,
      grouping_variable = "body_site_factor",
      permutation_count = 3
    )
    by_character <- permanova(
      x,
      grouping_variable = "body_site",
      permutation_count = 3
    )

    expect_equal(object = by_factor$f_value, expected = by_character$f_value)
  })

  describe("argument validation", {
    # Builds a CLR dataset whose sample data has a `group` column with the given
    # values, so each case can control the grouping exactly.
    with_group <- function(group) {
      sample_data <- example_dataset$sample_data
      sample_data$group <- group
      micropraxis(
        counts = example_dataset$counts,
        sample_data = sample_data
      ) |>
        replace_zeros_constant(0.5) |>
        clr(log_base = exp(1))
    }

    sample_count <- nrow(example_dataset$counts)

    it("fails when the grouping variable is not a sample data column", {
      x <- with_group(example_dataset$sample_data$body_site)

      expect_error(
        permanova(x, grouping_variable = "nope", permutation_count = 3),
        regexp = "not a column of the sample data: nope",
        class = "micropraxis_assertion_error"
      )
    })

    it("fails when the grouping variable is not a single name", {
      x <- with_group(example_dataset$sample_data$body_site)

      expect_error(
        permanova(
          x,
          grouping_variable = c("group", "body_site"),
          permutation_count = 3
        ),
        regexp = "single sample data column name",
        class = "micropraxis_assertion_error"
      )
    })

    # Samples with NA used to count toward the total sum of squares but no
    # group's, inflating the F statistic without warning.
    it("fails when the grouping variable has NA values", {
      group <- example_dataset$sample_data$body_site
      group[[1]] <- NA
      x <- with_group(group)

      expect_error(
        permanova(x, grouping_variable = "group", permutation_count = 3),
        regexp = "has NA values: group",
        class = "micropraxis_assertion_error"
      )
    })

    it("fails when the grouping variable has only one level", {
      x <- with_group(rep("a", sample_count))

      expect_error(
        permanova(x, grouping_variable = "group", permutation_count = 3),
        regexp = "at least 2 levels",
        class = "micropraxis_assertion_error"
      )
    })

    it("fails when every level has only one sample", {
      x <- with_group(paste0("level_", seq_len(sample_count)))

      expect_error(
        permanova(x, grouping_variable = "group", permutation_count = 3),
        regexp = "more than one sample",
        class = "micropraxis_assertion_error"
      )
    })

    # scikit-bio accepts this too: the single-sample level adds nothing to the
    # within-group sum of squares but the test is still defined.
    it("gives a finite F when only some levels have a single sample", {
      group <- example_dataset$sample_data$body_site
      group[[1]] <- "singleton"
      x <- with_group(group)

      result <- permanova(x, grouping_variable = "group", permutation_count = 3)

      expect_true(is.finite(result$f_value))
    })

    # Zero permutations used to give a p-value of 1.
    it("fails when permutation_count is 0", {
      x <- with_group(example_dataset$sample_data$body_site)

      expect_error(
        permanova(x, grouping_variable = "group", permutation_count = 0),
        regexp = "permutation_count must be a whole number of at least 1",
        class = "micropraxis_assertion_error"
      )
    })
  })
})

describe("errors from permanova()", {
  it("name permanova() as the call", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_constant(zero_replacement_value = 0.5) |>
      clr(log_base = 2)

    error <- expect_error(
      permanova(x, grouping_variable = "nope", permutation_count = 3),
      regexp = "not a column of the sample data: nope",
      class = "micropraxis_assertion_error"
    )

    expect_identical(object = error$call[[1]], expected = quote(permanova))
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
    set.seed(1)
    result <- permanova(
      reference_clr_dataset(),
      grouping_variable = "group",
      permutation_count = 5
    )
    next_draw <- runif(1)

    expect_equal(
      object = result$f_value,
      expected = 68.55588604,
      tolerance = 1e-6
    )
    expect_equal(
      object = result$f_value_null_distribution,
      expected = c(
        1.124947775,
        0.8466731171,
        0.5440649732,
        0.3911409191,
        0.3882569624
      ),
      tolerance = 1e-6
    )
    expect_equal(object = result$p_value, expected = 1 / 6, tolerance = 1e-6)
    expect_identical(object = next_draw, expected = 0.18621760141104460)
  })
})

# The documentation says permanova() follows scikit-bio. The expected values are
# scikit-bio's, written by data-raw/oracles/scikit_bio.py (`just
# generate_scikit_bio_oracle`). Only the observed pseudo-F is compared, since
# the permuted ones depend on each package's random number generator.
#
# The pseudo-F weights each group's sum of squares by its size, so the cases
# differ in their group sizes.
describe("agreement with scikit-bio", {
  x <- scikit_bio_oracle_dataset()
  expected <- utils::read.delim(
    test_path("fixtures", "scikit_bio", "permanova.tsv")
  )

  it("gives scikit-bio's pseudo-F when the groups are the same size", {
    result <- permanova(
      x,
      grouping_variable = "equal_groups",
      permutation_count = 1
    )

    expect_equal(
      object = result$f_value,
      expected = expected$f_value[
        expected$grouping_variable == "equal_groups"
      ]
    )
  })

  it("gives scikit-bio's pseudo-F when the groups differ in size", {
    result <- permanova(
      x,
      grouping_variable = "unequal_groups",
      permutation_count = 1
    )

    expect_equal(
      object = result$f_value,
      expected = expected$f_value[
        expected$grouping_variable == "unequal_groups"
      ]
    )
  })

  it("gives scikit-bio's pseudo-F when a group has a single sample", {
    result <- permanova(
      x,
      grouping_variable = "singleton_group",
      permutation_count = 1
    )

    expect_equal(
      object = result$f_value,
      expected = expected$f_value[
        expected$grouping_variable == "singleton_group"
      ]
    )
  })
})
