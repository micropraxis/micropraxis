# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("linda", {
  snapshot_format <- function(x, digits = 6) {
    y <- x

    y$compositional_bias <- signif(y$compositional_bias, digits)

    y$differential_abundance <- lapply(y$differential_abundance, function(dat) {
      apply(dat, 2, function(x) {
        signif(x, digits = digits)
      })
    })

    # Unclassed so the snapshot pins the result values, which the class's
    # print method summarizes away.
    unclass(y)
  }

  test_that("this linda impl matches original", {
    # See _create_test_data folder for creating this data.
    linda_00_input <- readRDS(test_path("test_data", "linda_00_input.rds"))
    linda_00_output <- readRDS(test_path("test_data", "linda_00_output.rds"))

    x <- micropraxis::micropraxis(
      t(linda_00_input$otus),
      # TODO: change this test data to use the new sample_data name
      linda_00_input$metadata
    ) |>
      micropraxis::clr(log_base = 2)

    result <- micropraxis::linda(
      x,
      fixed_effects = ~ Smoke + Sex,
      random_effects = ~ 1 | SubjectID,
      p_adjustment_method = "BH"
    )

    # To check p value cutoff. This is the same value as in the test oracle.
    alpha_cutoff <- 0.1

    # We manually check the results since they won't all be the same, and
    # different things are allowed to be different amounts of "the same".

    # NOTE: the degrees of freedom (df) won't be the same as they use different estimation methods.

    # Terms should be the same
    expect_equal(
      names(result$differential_abundance),
      linda_00_output$variables
    )

    # Bias estimates should be quite close
    names(result$compositional_bias) <- NULL # ignore names, as original linda doesn't have them
    expect_equal(result$compositional_bias, linda_00_output$bias, tolerance = 1e-5)

    # Smokey output

    # Whether to reject or not should be the same
    smokey_reject <- result$differential_abundance$Smokey$adjusted_p_value <= alpha_cutoff
    expect_equal(
      smokey_reject,
      linda_00_output$output$Smokey$reject
    )

    # Some aspects of the results should be very similar regardless of the
    # difference in df estimation.
    expect_equal(
      result$differential_abundance$Smokey$base_mean,
      linda_00_output$output$Smokey$baseMean,
      tolerance = 1e-5
    )
    expect_equal(
      result$differential_abundance$Smokey$log_fold_change,
      linda_00_output$output$Smokey$log2FoldChange,
      tolerance = 1e-5
    )
    expect_equal(
      result$differential_abundance$Smokey$log_fold_change_standard_error,
      linda_00_output$output$Smokey$lfcSE,
      tolerance = 1e-5
    )
    expect_equal(
      result$differential_abundance$Smokey$statistic,
      linda_00_output$output$Smokey$stat,
      tolerance = 1e-5
    )

    # p-values will be less similar, though still pretty similar!
    expect_equal(
      result$differential_abundance$Smokey$p_value,
      linda_00_output$output$Smokey$pvalue,
      tolerance = 1e-3
    )

    # The adjusted p-values are a bit further apart, because of the df estimation
    # used in lmerTest.
    expect_equal(
      result$differential_abundance$Smokey$adjusted_p_value,
      linda_00_output$output$Smokey$padj,
      tolerance = 1e-2
    )

    # Sexmale output (same tests as for Smokey)

    # Whether to reject or not sure be the same
    sexmale_reject <- result$differential_abundance$Sexmale$adjusted_p_value <= alpha_cutoff
    expect_equal(
      sexmale_reject,
      linda_00_output$output$Sexmale$reject
    )

    # Some aspects of the results should be very similar regardless of the
    # difference in df estimation.
    expect_equal(
      result$differential_abundance$Sexmale$base_mean,
      linda_00_output$output$Sexmale$baseMean,
      tolerance = 1e-5
    )
    expect_equal(
      result$differential_abundance$Sexmale$log_fold_change,
      linda_00_output$output$Sexmale$log2FoldChange,
      tolerance = 1e-5
    )
    expect_equal(
      result$differential_abundance$Sexmale$log_fold_change_standard_error,
      linda_00_output$output$Sexmale$lfcSE,
      tolerance = 1e-5
    )
    expect_equal(
      result$differential_abundance$Sexmale$statistic,
      linda_00_output$output$Sexmale$stat,
      tolerance = 1e-5
    )

    # p-values will be less similar, though still pretty similar!
    expect_equal(
      result$differential_abundance$Sexmale$p_value,
      linda_00_output$output$Sexmale$pvalue,
      tolerance = 1e-3
    )

    # The adjusted p-values are a bit further apart, because of the df estimation
    # used in lmerTest.
    expect_equal(
      result$differential_abundance$Sexmale$adjusted_p_value,
      linda_00_output$output$Sexmale$padj,
      tolerance = 1e-2
    )
  })

  # Test data (linda needs a real-ish amount of data because it is fitting models)

  test_linda__sample_data <- data.frame(
    SampleID = paste0("S", 1:10),
    Group = c(
      rep("Control", times = 5),
      rep("Treatment", times = 5)
    ),
    Individual = c(1, 1, 2, 2, 3, 3, 4, 4, 5, 5),
    Days = rep(c(0, 10), times = 5),
    stringsAsFactors = FALSE,
    row.names = paste0("S", 1:10)
  )

  # Seeded so every run fits the same data. Unseeded, an occasional draw gave
  # some feature a singular random-effects fit, which nlme::lme() reports as an
  # error, so the random-effects tests failed intermittently.
  set.seed(1)
  test_linda__counts <- matrix(
    rnbinom(n = 10 * 50, mu = 10, size = 10),
    nrow = 10,
    ncol = 50,
    dimnames = list(
      sample_names = test_linda__sample_data$SampleID,
      asv_names = paste0("ASV", 1:50)
    )
  )
  test_linda__counts[test_linda__counts == 0] <- 1

  test_linda__make_dataset <- function() {
    micropraxis(
      counts = test_linda__counts,
      sample_data = test_linda__sample_data
    )
  }

  test_linda__basic_fixed_effects <- ~Group

  describe("CLR log base", {
    fit_linda <- function(base, random_effects = NULL) {
      test_linda__make_dataset() |>
        clr(log_base = base) |>
        linda(
          fixed_effects = ~Group,
          random_effects = random_effects,
          p_adjustment_method = "BH"
        )
    }

    it("produces equivalent fixed-effects output for any CLR base", {
      base_two_result <- fit_linda(base = 2)

      for (base in c(10, exp(1), 0.5)) {
        result <- fit_linda(base = base)

        expect_equal(
          object = as.data.frame(result),
          expected = as.data.frame(base_two_result),
          tolerance = 1e-8
        )
        expect_equal(
          object = result$compositional_bias,
          expected = base_two_result$compositional_bias,
          tolerance = 1e-8
        )
      }
    })

    it("rejects CLR data without a recorded base before fitting", {
      x <- test_linda__make_dataset() |> clr(log_base = 2)
      state <- attr(x, "micropraxis_state", exact = TRUE)
      state$log_base <- NULL
      attr(x, "micropraxis_state") <- state

      expect_error(
        linda(
          x,
          fixed_effects = ~Group,
          random_effects = NULL,
          p_adjustment_method = "BH"
        ),
        class = "micropraxis_assertion_error"
      )
    })

    it("produces equivalent random-effects output for any CLR base", {
      random_effects <- ~ 1 | Individual
      base_two_result <- fit_linda(
        base = 2,
        random_effects = random_effects
      )

      for (base in c(10, exp(1), 0.5)) {
        result <- fit_linda(
          base = base,
          random_effects = random_effects
        )

        expect_equal(
          object = as.data.frame(result),
          expected = as.data.frame(base_two_result),
          tolerance = 1e-6
        )
        expect_equal(
          object = result$compositional_bias,
          expected = base_two_result$compositional_bias,
          tolerance = 1e-6
        )
      }
    })
  })

  # Validation -----------------------------------------------------------------

  # LinDA has some rules about the data. Let's check that these are enforced.

  describe("effects formulas", {
    it("accepts one-sided fixed-effects formulas", {
      x <- test_linda__make_dataset() |> clr(log_base = 2)

      result <- linda(
        x,
        fixed_effects = ~Group,
        random_effects = NULL,
        p_adjustment_method = "BH"
      )

      expect_s3_class(result, "micropraxis_linda")
    })

    it("accepts NULL random effects", {
      x <- test_linda__make_dataset() |> clr(log_base = 2)

      result <- linda(
        x,
        fixed_effects = ~Group,
        random_effects = NULL,
        p_adjustment_method = "BH"
      )

      # A fixed-effects fit with ten samples and two coefficients (intercept
      # and Group) has 10 - 2 residual degrees of freedom for every feature.
      expect_equal(
        object = unique(
          result$differential_abundance$GroupTreatment$degrees_of_freedom
        ),
        expected = 8
      )
    })

    it("rejects character fixed effects", {
      x <- test_linda__make_dataset() |> clr(log_base = 2)

      expect_error(
        linda(
          x,
          fixed_effects = "~ Group",
          random_effects = NULL,
          p_adjustment_method = "BH"
        ),
        regexp = "`fixed_effects` must be a one-sided formula",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects two-sided fixed-effects formulas", {
      x <- test_linda__make_dataset() |> clr(log_base = 2)

      expect_error(
        linda(
          x,
          fixed_effects = response ~ Group,
          random_effects = NULL,
          p_adjustment_method = "BH"
        ),
        regexp = "`fixed_effects` must be a one-sided formula",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects character random effects", {
      x <- test_linda__make_dataset() |> clr(log_base = 2)

      expect_error(
        linda(
          x,
          fixed_effects = ~Group,
          random_effects = "~ 1 | Individual",
          p_adjustment_method = "BH"
        ),
        regexp = "`random_effects` must be a one-sided formula",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects two-sided random-effects formulas", {
      x <- test_linda__make_dataset() |> clr(log_base = 2)

      expect_error(
        linda(
          x,
          fixed_effects = ~Group,
          random_effects = response ~ 1 | Individual,
          p_adjustment_method = "BH"
        ),
        regexp = "`random_effects` must be a one-sided formula",
        class = "micropraxis_assertion_error"
      )
    })

    it("uses functions from the fixed-effects formula environment", {
      x <- test_linda__make_dataset() |> clr(log_base = 2)
      identity_effect <- function(value) value
      fixed_effects <- ~ identity_effect(Days)

      result <- linda(
        x,
        fixed_effects = fixed_effects,
        random_effects = NULL,
        p_adjustment_method = "BH"
      )

      expect_true(
        "identity_effect(Days)" %in% names(result$differential_abundance)
      )
    })
  })

  describe("when a mixed-effects model cannot be fit", {
    it("stops with a data error naming the feature", {
      # Every sample has the same composition, so each feature's CLR values
      # are constant and nlme::lme() fails to converge on the first feature.
      sample_data <- data.frame(
        Group = rep(c("a", "b"), each = 4),
        Individual = rep(1:4, each = 2),
        row.names = paste0("S", 1:8)
      )
      counts <- outer(1:8, c(5, 10, 20, 40))
      dimnames(counts) <- list(rownames(sample_data), paste0("feature_", 1:4))
      x <- micropraxis(counts, sample_data = sample_data) |> clr(log_base = 2)

      expect_error(
        linda(
          x,
          fixed_effects = ~Group,
          random_effects = ~ 1 | Individual,
          p_adjustment_method = "BH"
        ),
        regexp = "could not be fit for feature 'feature_1'",
        class = "micropraxis_data_error"
      )
    })
  })

  describe("p-value adjustment method", {
    it("adjusts p-values with the named p.adjust method", {
      x <- test_linda__make_dataset() |> clr(log_base = 2)

      result <- linda(
        x,
        fixed_effects = ~Group,
        random_effects = NULL,
        p_adjustment_method = "bonferroni"
      )

      group_result <- result$differential_abundance[[1]]
      expect_equal(
        object = group_result$adjusted_p_value,
        expected = stats::p.adjust(group_result$p_value, method = "bonferroni")
      )
    })

    # p.adjust() itself would accept "bonf" as a prefix of "bonferroni".
    it("rejects a prefix of a method name", {
      x <- test_linda__make_dataset() |> clr(log_base = 2)

      expect_error(
        linda(
          x,
          fixed_effects = ~Group,
          random_effects = NULL,
          p_adjustment_method = "bonf"
        ),
        regexp = "`p_adjustment_method` must be one of",
        class = "micropraxis_assertion_error"
      )
    })
  })

  test_that("linda throws if any counts are NA", {
    x <- test_linda__make_dataset()
    x |> clr(log_base = 2)

    # User messes with the internal table data
    x$counts[1, 1] <- NA

    # And we get an error!
    expect_error(
      linda(
        x,
        fixed_effects = ~Group,
        random_effects = NULL,
        p_adjustment_method = "BH"
      ),
      class = "micropraxis_assertion_error"
    )
  })

  test_that("linda throws if fixed_effects has good & bad variables", {
    x <- test_linda__make_dataset() |> clr(log_base = 2)

    expect_error(
      # Group is in there BadVar is not
      linda(
        x,
        fixed_effects = ~ Group + BadVar,
        random_effects = NULL,
        p_adjustment_method = "BH"
      ),
      regexp = "not present in the sample data: BadVar$",
      class = "micropraxis_assertion_error"
    )
  })

  test_that("linda throws if fixed_effects has only bad variables", {
    x <- test_linda__make_dataset() |> clr(log_base = 2)

    expect_error(
      # Group is in there BadVar is not
      linda(
        x,
        fixed_effects = ~BadVar,
        random_effects = NULL,
        p_adjustment_method = "BH"
      ),
      regexp = "not present in the sample data: BadVar$",
      class = "micropraxis_assertion_error"
    )
  })

  test_that("linda throws if random_effects has good & bad variables", {
    x <- test_linda__make_dataset() |> clr(log_base = 2)

    expect_error(
      # Group is in there BadVar is not
      linda(
        x,
        fixed_effects = ~Group,
        random_effects = ~ Individual + BadVar,
        p_adjustment_method = "BH"
      ),
      regexp = "not present in the sample data: BadVar$",
      class = "micropraxis_assertion_error"
    )
  })

  test_that("linda throws if random_effects has only bad variables", {
    x <- test_linda__make_dataset() |> clr(log_base = 2)

    expect_error(
      # Group is in there BadVar is not
      linda(
        x,
        fixed_effects = ~Group,
        random_effects = ~BadVar,
        p_adjustment_method = "BH"
      ),
      regexp = "not present in the sample data: BadVar$",
      class = "micropraxis_assertion_error"
    )
  })

  test_that("linda throws state_error when data is not CLR-transformed", {
    x <- test_linda__make_dataset()

    expect_error(
      linda(
        x,
        fixed_effects = test_linda__basic_fixed_effects,
        random_effects = NULL,
        p_adjustment_method = "BH"
      ),
      class = "micropraxis_state_error"
    )
  })

  test_that("NA in sample data are handled correctly", {
    # This is something the user should filter out
    # TODO: docs
    # TODO: is this a state or assertion error? Probably assertion, because the state error is for validation of dataset itself. And the dataset isn't in a bad state, just what the user wants to do with it.

    # We do it like this so we can mess with the internals for the tests.
    make_test_data <- function() {
      sample_data <- data.frame(
        SampleID = paste0("S", 1:10),
        Group = c(
          rep("Control", times = 5),
          rep("Treatment", times = 5)
        ),
        Individual = c(1, 1, 2, 2, 3, 3, 4, 4, 5, 5),
        Days = rep(c(0, 10), times = 5),
        stringsAsFactors = FALSE,
        row.names = paste0("S", 1:10)
      )

      counts <- matrix(
        rnbinom(n = 10 * 50, mu = 10, size = 10),
        nrow = 10,
        ncol = 50,
        dimnames = list(
          sample_names = test_linda__sample_data$SampleID,
          asv_names = paste0("ASV", 1:50)
        )
      )
      counts[counts == 0] <- 1

      x <- micropraxis(counts = counts, sample_data = sample_data) |>
        clr(log_base = 2)

      x
    }

    test_that("linda throws if sample has NA in any fixed effect variable", {
      x <- make_test_data()

      x$sample_data$Group[1] <- NA

      expect_error(
        linda(
          x,
          fixed_effects = ~Group,
          random_effects = NULL,
          p_adjustment_method = "BH"
        ),
        class = "micropraxis_assertion_error",
        regexp = "Group"
      )
    })

    test_that("linda throws if sample has NA in any random effect variable", {
      x <- make_test_data()

      x$sample_data$Individual[1] <- NA

      expect_error(
        linda(
          x,
          fixed_effects = ~Group,
          random_effects = ~Individual,
          p_adjustment_method = "BH"
        ),
        class = "micropraxis_assertion_error",
        regexp = "Individual"
      )
    })
  })

  test_that("linda objects have the correct class hierarchy", {
    result <- test_linda__make_dataset() |>
      clr(log_base = 2) |>
      linda(
        fixed_effects = ~Group,
        random_effects = NULL,
        p_adjustment_method = "BH"
      )

    expect_s3_class(result, "micropraxis_linda")
    expect_s3_class(result, "micropraxis")
  })

  # Every list element is a public field, so changing these names is a
  # versioned change and must be deliberate.
  it("has exactly the documented fields", {
    result <- test_linda__make_dataset() |>
      clr(log_base = 2) |>
      linda(
        fixed_effects = ~Group,
        random_effects = NULL,
        p_adjustment_method = "BH"
      )

    expect_named(
      object = unclass(result),
      expected = c(
        "compositional_bias",
        "compositional_bias_estimator",
        "differential_abundance"
      )
    )
  })

  describe("compositional bias estimator", {
    fit <- function() {
      test_linda__make_dataset() |>
        clr(log_base = 2) |>
        linda(
          fixed_effects = ~Group,
          random_effects = NULL,
          p_adjustment_method = "BH"
        )
    }

    it("records the mode when it can be estimated", {
      expect_identical(
        object = fit()$compositional_bias_estimator,
        expected = c(GroupTreatment = "mode")
      )
    })

    describe("when the mode cannot be estimated", {
      # The meanshift mode estimate does not fail on any data a dataset can
      # hold that is easy to build, so the failure is simulated.
      local_mocked_bindings(mlv = function(...) stop("simulated failure"))

      it("records the median", {
        result <- suppressMessages(fit())

        expect_identical(
          object = result$compositional_bias_estimator,
          expected = c(GroupTreatment = "median")
        )
      })

      it("uses the median of the log fold changes as the bias", {
        result <- suppressMessages(fit())
        uncorrected <- result$differential_abundance$GroupTreatment$log_fold_change +
          result$compositional_bias[["GroupTreatment"]]

        expect_equal(
          object = result$compositional_bias[["GroupTreatment"]],
          expected = stats::median(uncorrected)
        )
      })

      it("says so with a micropraxis message naming the term", {
        expect_message(
          object = fit(),
          regexp = "term 'GroupTreatment'.*median",
          class = "micropraxis_message"
        )
      })
    })
  })

  test_that("linda extends the provenance chain", {
    result <- test_linda__make_dataset() |>
      clr(log_base = 2) |>
      linda(
        fixed_effects = ~Group,
        random_effects = NULL,
        p_adjustment_method = "BH"
      )

    expect_length(provenance(result), 3)

    expect_provenance_step(
      result,
      step = "linda",
      arguments = list(
        fixed_effects = ~Group,
        random_effects = NULL,
        p_adjustment_method = "BH"
      )
    )
  })

  # This is a test for one of the upstream fixes to linda.
  test_that("bind_lm_summary_coefs handles both the multivariate (list) and univariate (matrix) coef(summary(fit)) shapes", {
    set.seed(1)
    z <- data.frame(g = rep(c("a", "b"), each = 5))

    # Multivariate response (more than one taxon): coef(summary(fit)) is a list.
    w_multi <- matrix(rnorm(20), nrow = 10, ncol = 2)
    fit_multi <- lm(w_multi ~ g, data = z)
    expect_true(is.list(coef(summary(fit_multi))))
    res_multi <- bind_lm_summary_coefs(fit_multi)
    expect_true(is.matrix(res_multi))
    expect_equal(nrow(res_multi), 4) # 2 coefs x 2 responses

    # Univariate response (single taxon): coef(summary(fit)) is a plain matrix.
    w_uni <- matrix(rnorm(10), nrow = 10, ncol = 1)
    fit_uni <- lm(w_uni ~ g, data = z)
    expect_false(is.list(coef(summary(fit_uni))))
    res_uni <- bind_lm_summary_coefs(fit_uni)
    expect_true(is.matrix(res_uni))
    expect_equal(nrow(res_uni), 2) # 2 coefs x 1 response
  })

  describe("output format", {
    nsamples <- 27
    nfeatures <- 4

    x <- micropraxis(
      counts = matrix(
        runif(1, 100, n = nsamples * nfeatures),
        nrow = nsamples,
        ncol = nfeatures,
        dimnames = list(
          paste0("sample_", seq_len(nsamples)),
          paste0("feature_", seq_len(nfeatures))
        )
      ),
      sample_data = data.frame(
        day = rep(c(0, 7, 14), each = 9),
        dose = rep(rep(c("Low", "Medium", "High"), each = 3), times = 3),
        subject = rep(paste0("Subj_", seq_len(9)), times = 3),
        row.names = paste0("sample_", seq_len(27))
      )
    ) |>
      clr(log_base = 2)

    describe("without random effects", {
      it("formats a single fixed-effect coefficient", {
        y <- x |>
          linda(
            fixed_effects = ~day,
            random_effects = NULL,
            p_adjustment_method = "BH"
          )

        snapshot_format(y) |> expect_snapshot()
      })

      it("formats multiple coefficients from one categorical predictor", {
        y <- x |>
          linda(
            fixed_effects = ~dose,
            random_effects = NULL,
            p_adjustment_method = "BH"
          )

        snapshot_format(y) |> expect_snapshot()
      })

      it("formats coefficients from multiple fixed-effect predictors", {
        y <- x |>
          linda(
            fixed_effects = ~ day + dose,
            random_effects = NULL,
            p_adjustment_method = "BH"
          )

        snapshot_format(y) |> expect_snapshot()
      })
    })

    describe("with random effects", {
      it("formats mixed-model results consistently with fixed-effect results", {
        y <- x |>
          linda(
            fixed_effects = ~ day + dose,
            random_effects = ~ 1 | subject,
            p_adjustment_method = "BH"
          )

        snapshot_format(y) |> expect_snapshot()
      })
    })

    describe("as.data.frame", {
      it("outputs tidy data frame, e.g., for ggplot2", {
        y <- x |>
          linda(
            fixed_effects = ~ day + dose,
            random_effects = ~ 1 | subject,
            p_adjustment_method = "BH"
          )

        y_df <- as.data.frame(y)

        # Round the numeric part
        y_df[, -c(1, 2)] <- y_df[, -c(1, 2)] |> apply(2, signif, digits = 6)

        expect_snapshot(y_df)
      })
    })
  })

  describe("s3 methods", {
    nsamples <- 27
    nfeatures <- 4

    x <- micropraxis(
      counts = matrix(
        runif(1, 100, n = nsamples * nfeatures),
        nrow = nsamples,
        ncol = nfeatures,
        dimnames = list(
          paste0("sample_", seq_len(nsamples)),
          paste0("feature_", seq_len(nfeatures))
        )
      ),
      sample_data = data.frame(
        day = rep(c(0, 7, 14), each = 9),
        dose = rep(rep(c("Low", "Medium", "High"), each = 3), times = 3),
        subject = rep(paste0("Subj_", seq_len(9)), times = 3),
        row.names = paste0("sample_", seq_len(27))
      )
    )

    it("only works with micropraxis datasets", {
      y <- x |>
        test_divnet_community_estimates(~dose) |>
        clr(log_base = 2)

      expect_error(
        linda(
          y,
          fixed_effects = ~ day + dose,
          random_effects = ~ 1 | subject,
          p_adjustment_method = "BH"
        ),
        class = "micropraxis_dispatch_error"
      )
    })
  })
})

describe("errors from linda()", {
  it("name linda() as the call when an effects formula is rejected", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_constant(zero_replacement_value = 0.5) |>
      clr(log_base = 2)

    error <- expect_error(
      linda(
        x,
        fixed_effects = "Group",
        random_effects = NULL,
        p_adjustment_method = "BH"
      ),
      regexp = "`fixed_effects` must be a one-sided formula",
      class = "micropraxis_assertion_error"
    )

    expect_identical(object = error$call[[1]], expected = quote(linda))
  })
})
