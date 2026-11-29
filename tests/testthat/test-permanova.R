# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("permanova", {
  example_dataset <- micropraxis(
    counts = moving_pictures$counts[, 1:20],
    sample_data = moving_pictures$sample_data[
      rownames(moving_pictures$counts),
    ]
  )

  it("fails to run on divnet community estimates", {
    x <- suppressMessages(divnet_community_estimates(
      example_dataset,
      covariates = ~BodySite,
      base_feature_index = 1,
      em_iterations = 10,
      em_burn = 5,
      mc_iterations = 10,
      mc_burn = 5,
      step_size = 0.01,
      zero_replacement_value = 0.5,
      bootstrap_count = 2
    ))

    x <- x |> clr(base = exp(1))

    testthat::expect_error(permanova(
      x,
      grouping_variable = "BodySite",
      permutation_count = 3
    ))
  })

  it("has the correct class hierarchy when run on micropraxis objects", {
    result <- example_dataset |>
      replace_zeros_pseudocount(0.5) |>
      clr(base = exp(1)) |>
      permanova(
        grouping_variable = "BodySite",
        permutation_count = 3
      )

    expect_s3_class(result, "micropraxis_permanova")
    expect_s3_class(result, "micropraxis")
  })

  # Every list element is a public field, so changing these names is a
  # versioned change and must be deliberate.
  it("has exactly the documented fields", {
    result <- example_dataset |>
      replace_zeros_pseudocount(0.5) |>
      clr(base = exp(1)) |>
      permanova(
        grouping_variable = "BodySite",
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
    sample_data$Sample <- sample_data$BodySite
    x <- micropraxis(
      counts = example_dataset$counts,
      sample_data = sample_data
    ) |>
      replace_zeros_pseudocount(0.5) |>
      clr(base = exp(1))

    by_sample <- permanova(
      x,
      grouping_variable = "Sample",
      permutation_count = 3
    )
    by_body_site <- permanova(
      x,
      grouping_variable = "BodySite",
      permutation_count = 3
    )

    expect_equal(object = by_sample$f_value, expected = by_body_site$f_value)
  })
})
