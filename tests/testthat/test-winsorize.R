# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("checking data and state conditions", {
  it("throws if data isn't counts", {
    # Some log transformed data
    x <- test_dataset_clr()

    expect_error(
      winsorize(x, outlier_proportion = 0.03),
      class = "micropraxis_state_error"
    )
  })

  it("throws if data is already winsorized", {
    x <- micropraxis(counts = test_counts()) |>
      winsorize(outlier_proportion = 0.03)

    expect_error(
      winsorize(x, outlier_proportion = 0.03),
      class = "micropraxis_state_error"
    )
  })

  it("throws if data has been zero replaced", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_pseudocount(value = 0.5)

    expect_error(
      winsorize(x, outlier_proportion = 0.03),
      class = "micropraxis_state_error"
    )
  })
})

describe("provenance tracking", {
  it("extends the provenance chain", {
    x <- micropraxis(counts = test_counts())
    expect_length(provenance(x), 1)

    x <- x |> winsorize(outlier_proportion = 0.03)

    expect_length(provenance(x), 2)
    expect_provenance_step(
      x,
      step = "winsorize",
      arguments = list(outlier_proportion = 0.03)
    )
  })
})


describe("working with LinDA", {
  it("doesn't crash", {
    linda_00_input <- readRDS(test_path("test_data", "linda_00_input.rds"))

    testthat::expect_no_error({
      micropraxis(
        # Subset the OTUs to speed up the test. It's just a smoke test so not
        # important to have them all here.
        counts = t(linda_00_input$otus)[, 1:20],
        sample_data = linda_00_input$metadata
      ) |>
        winsorize(outlier_proportion = 0.03) |>
        replace_zeros_linda() |>
        clr(base = 2) |>
        linda(
          fixed_effects = ~ Smoke + Sex,
          random_effects = ~ 1 | SubjectID,
          p_adjustment_method = "BH"
        )
    })
  })
})

describe("s3 method", {
  it("throws correct error for bad input classes", {
    x <- micropraxis(
      counts = test_counts(),
      sample_data = test_sample_data()
    ) |>
      test_divnet_community_estimates(~group)

    expect_error(
      winsorize(x, outlier_proportion = 0.03),
      class = "micropraxis_dispatch_error"
    )
  })
})
