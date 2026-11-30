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

  it("throws if counts are not whole numbers", {
    counts <- test_counts()
    counts[1, 1] <- counts[1, 1] + 0.5
    x <- micropraxis(counts = counts)

    expect_error(
      winsorize(x, outlier_proportion = 0.03),
      class = "micropraxis_assertion_error"
    )
  })

  it("throws if data has been zero replaced", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_constant(zero_replacement_value = 0.5)

    expect_error(
      winsorize(x, outlier_proportion = 0.03),
      class = "micropraxis_state_error"
    )
  })
})

describe("validating outlier_proportion", {
  it("rejects an outlier proportion of 1", {
    x <- micropraxis(counts = test_counts())

    expect_error(
      object = winsorize(x, outlier_proportion = 1),
      regexp = "outlier_proportion must be a single number",
      class = "micropraxis_assertion_error"
    )
  })

  it("rejects TRUE rather than treating it as 1", {
    x <- micropraxis(counts = test_counts())

    expect_error(
      object = winsorize(x, outlier_proportion = TRUE),
      regexp = "outlier_proportion must be a single number",
      class = "micropraxis_assertion_error"
    )
  })

  it("rejects a negative outlier proportion", {
    x <- micropraxis(counts = test_counts())

    expect_error(
      object = winsorize(x, outlier_proportion = -0.03),
      regexp = "outlier_proportion must be a single number",
      class = "micropraxis_assertion_error"
    )
  })

  it("rejects a missing outlier proportion", {
    x <- micropraxis(counts = test_counts())

    expect_error(
      object = winsorize(x, outlier_proportion = NA_real_),
      regexp = "outlier_proportion must be a single number",
      class = "micropraxis_assertion_error"
    )
  })

  it("rejects more than one outlier proportion", {
    x <- micropraxis(counts = test_counts())

    expect_error(
      object = winsorize(x, outlier_proportion = c(0.03, 0.05)),
      regexp = "outlier_proportion must be a single number",
      class = "micropraxis_assertion_error"
    )
  })

  it("accepts an outlier proportion of 0 and leaves the counts unchanged", {
    x <- micropraxis(counts = test_counts())

    y <- winsorize(x, outlier_proportion = 0)

    expect_equal(object = y$counts, expected = x$counts)
  })
})

describe("when winsorizing would empty part of the data", {
  it("throws a data error if a rare feature would have all zero counts", {
    # rare_feature is nonzero in 1 of 40 samples, so its 0.97 quantile is 0
    # and its only count is clipped to 0.
    counts <- cbind(
      common_feature = rep(10, times = 40),
      rare_feature = c(5, rep(0, times = 39))
    )
    rownames(counts) <- paste0("sample_", 1:40)
    x <- micropraxis(counts = counts)

    expect_error(
      object = winsorize(x, outlier_proportion = 0.03),
      regexp = "rare_feature",
      class = "micropraxis_data_error"
    )
  })

  it("throws a data error if a sample would have all zero counts", {
    # feature_1 is 40% of every sample except the last, whose single count is
    # all feature_1. Clipping that sample to 40% leaves 0.4 counts, which
    # rounds to 0.
    counts <- cbind(
      feature_1 = c(rep(400, times = 39), 1),
      feature_2 = c(rep(600, times = 39), 0)
    )
    rownames(counts) <- paste0("sample_", 1:40)
    x <- micropraxis(counts = counts)

    expect_error(
      object = winsorize(x, outlier_proportion = 0.03),
      regexp = "sample_40",
      class = "micropraxis_data_error"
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
        #
        # The fixture's zeros were already replaced with 0.5; floor() restores
        # them, since winsorize() needs whole-number counts.
        counts = floor(t(linda_00_input$otus)[, 1:20]),
        sample_data = linda_00_input$metadata
      ) |>
        # Winsorizing empties features that are nonzero in fewer than about 3%
        # of samples, so remove rare features first, as LinDA does with its
        # prevalence filter.
        filter_features(where = function(feature) mean(feature > 0) >= 0.1) |>
        winsorize(outlier_proportion = 0.03) |>
        replace_zeros_linda() |>
        clr(log_base = 2) |>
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

describe("errors from winsorize()", {
  it("name winsorize() as the call", {
    x <- micropraxis(counts = test_counts())

    error <- expect_error(
      winsorize(x, outlier_proportion = 1),
      class = "micropraxis_assertion_error"
    )

    expect_identical(object = error$call[[1]], expected = quote(winsorize))
  })
})
