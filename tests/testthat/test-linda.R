# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("linda", {
  snapshot_format <- function(x, digits = 6) {
    y <- x

    y$bias <- signif(y$bias, digits)

    y$output <- lapply(y$output, function(dat) {
      apply(dat, 2, function(x) {
        signif(x, digits = digits)
      })
    })

    y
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
      micropraxis::clr(base = 2)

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

    # Variables should be the same
    expect_equal(result$variables, linda_00_output$variables)

    # Fit diagnostics should be the "same", taking into account our changes
    expect_equal(
      result$fit_diagnostics$model_type,
      "linear mixed-effects model"
    )
    expect_equal(
      linda_00_output$fit.diagnostics$model.type,
      "lmer"
    )
    expect_equal(
      result$fit_diagnostics$feature_count,
      linda_00_output$fit.diagnostics$n.taxa
    )
    expect_equal(
      result$fit_diagnostics$singular_count,
      linda_00_output$fit.diagnostics$n.singular
    )
    expect_equal(
      result$fit_diagnostics$convergence_count,
      linda_00_output$fit.diagnostics$n.convergence
    )
    expect_equal(
      result$fit_diagnostics$warning_messages,
      linda_00_output$fit.diagnostics$warning.messages
    )

    # Bias estimates should be quite close
    names(result$bias) <- NULL # ignore names, as original linda doesn't have them
    expect_equal(result$bias, linda_00_output$bias, tolerance = 1e-5)

    # Smokey output

    # Whether to reject or not should be the same
    smokey_reject <- result$output$Smokey$AdjustedPValue <= alpha_cutoff
    expect_equal(
      smokey_reject,
      linda_00_output$output$Smokey$reject
    )

    # Some aspects of the results should be very similar regardless of the
    # difference in df estimation.
    expect_equal(
      result$output$Smokey$BaseMean,
      linda_00_output$output$Smokey$baseMean,
      tolerance = 1e-5
    )
    expect_equal(
      result$output$Smokey$LogFoldChange,
      linda_00_output$output$Smokey$log2FoldChange,
      tolerance = 1e-5
    )
    expect_equal(
      result$output$Smokey$LogFoldChangeStandardError,
      linda_00_output$output$Smokey$lfcSE,
      tolerance = 1e-5
    )
    expect_equal(
      result$output$Smokey$Statistic,
      linda_00_output$output$Smokey$stat,
      tolerance = 1e-5
    )

    # p-values will be less similar, though still pretty similar!
    expect_equal(
      result$output$Smokey$PValue,
      linda_00_output$output$Smokey$pvalue,
      tolerance = 1e-3
    )

    # The adjusted p-values are a bit further apart, because of the df estimation
    # used in lmerTest.
    expect_equal(
      result$output$Smokey$AdjustedPValue,
      linda_00_output$output$Smokey$padj,
      tolerance = 1e-2
    )

    # Sexmale output (same tests as for Smokey)

    # Whether to reject or not sure be the same
    sexmale_reject <- result$output$Sexmale$AdjustedPValue <= alpha_cutoff
    expect_equal(
      sexmale_reject,
      linda_00_output$output$Sexmale$reject
    )

    # Some aspects of the results should be very similar regardless of the
    # difference in df estimation.
    expect_equal(
      result$output$Sexmale$BaseMean,
      linda_00_output$output$Sexmale$baseMean,
      tolerance = 1e-5
    )
    expect_equal(
      result$output$Sexmale$LogFoldChange,
      linda_00_output$output$Sexmale$log2FoldChange,
      tolerance = 1e-5
    )
    expect_equal(
      result$output$Sexmale$LogFoldChangeStandardError,
      linda_00_output$output$Sexmale$lfcSE,
      tolerance = 1e-5
    )
    expect_equal(
      result$output$Sexmale$Statistic,
      linda_00_output$output$Sexmale$stat,
      tolerance = 1e-5
    )

    # p-values will be less similar, though still pretty similar!
    expect_equal(
      result$output$Sexmale$PValue,
      linda_00_output$output$Sexmale$pvalue,
      tolerance = 1e-3
    )

    # The adjusted p-values are a bit further apart, because of the df estimation
    # used in lmerTest.
    expect_equal(
      result$output$Sexmale$AdjustedPValue,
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

  test_linda__make_mpd <- function() {
    micropraxis(
      counts = test_linda__counts,
      sample_data = test_linda__sample_data
    )
  }

  test_linda__basic_fixed_effects <- ~Group

  # Validation -----------------------------------------------------------------

  # LinDA has some rules about the data. Let's check that these are enforced.

  describe("effects formulas", {
    it("accepts one-sided fixed-effects formulas", {
      x <- test_linda__make_mpd() |> clr(base = 2)

      result <- linda(x, fixed_effects = ~Group)

      expect_s3_class(result, "micropraxis_linda")
    })

    it("accepts NULL random effects", {
      x <- test_linda__make_mpd() |> clr(base = 2)

      result <- linda(
        x,
        fixed_effects = ~Group,
        random_effects = NULL
      )

      expect_equal(
        object = result$fit_diagnostics$model_type,
        expected = "linear fixed-effects model"
      )
    })

    it("rejects character fixed effects", {
      x <- test_linda__make_mpd() |> clr(base = 2)

      expect_error(
        linda(x, fixed_effects = "~ Group"),
        regexp = "`fixed_effects` must be a one-sided formula",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects two-sided fixed-effects formulas", {
      x <- test_linda__make_mpd() |> clr(base = 2)

      expect_error(
        linda(x, fixed_effects = response ~ Group),
        regexp = "`fixed_effects` must be a one-sided formula",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects character random effects", {
      x <- test_linda__make_mpd() |> clr(base = 2)

      expect_error(
        linda(
          x,
          fixed_effects = ~Group,
          random_effects = "~ 1 | Individual"
        ),
        regexp = "`random_effects` must be a one-sided formula",
        class = "micropraxis_assertion_error"
      )
    })

    it("rejects two-sided random-effects formulas", {
      x <- test_linda__make_mpd() |> clr(base = 2)

      expect_error(
        linda(
          x,
          fixed_effects = ~Group,
          random_effects = response ~ 1 | Individual
        ),
        regexp = "`random_effects` must be a one-sided formula",
        class = "micropraxis_assertion_error"
      )
    })

    it("uses functions from the fixed-effects formula environment", {
      x <- test_linda__make_mpd() |> clr(base = 2)
      identity_effect <- function(value) value
      fixed_effects <- ~ identity_effect(Days)

      result <- linda(x, fixed_effects = fixed_effects)

      expect_true("identity_effect(Days)" %in% result$variables)
    })
  })

  test_that("linda throws if any counts are NA", {
    x <- test_linda__make_mpd()
    x |> clr(base = 2)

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
    x <- test_linda__make_mpd() |> clr(base = 2)

    expect_error(
      # Group is in there BadVar is not
      linda(x, fixed_effects = ~ Group + BadVar),
      class = "micropraxis_assertion_error"
    )
  })

  test_that("linda throws if fixed_effects has only bad variables", {
    x <- test_linda__make_mpd() |> clr(base = 2)

    expect_error(
      # Group is in there BadVar is not
      linda(x, fixed_effects = ~BadVar),
      class = "micropraxis_assertion_error"
    )
  })

  test_that("linda throws if random_effects has good & bad variables", {
    x <- test_linda__make_mpd() |> clr(base = 2)

    expect_error(
      # Group is in there BadVar is not
      linda(
        x,
        fixed_effects = ~Group,
        random_effects = ~ Individual + BadVar
      ),
      class = "micropraxis_assertion_error"
    )
  })

  test_that("linda throws if random_effects has only bad variables", {
    x <- test_linda__make_mpd() |> clr(base = 2)

    expect_error(
      # Group is in there BadVar is not
      linda(
        x,
        fixed_effects = ~Group,
        random_effects = ~BadVar
      ),
      class = "micropraxis_assertion_error"
    )
  })

  test_that("linda throws state_error when data is not CLR-transformed", {
    x <- test_linda__make_mpd()

    expect_error(
      linda(x, fixed_effects = test_linda__basic_fixed_effects),
      class = "micropraxis_state_error"
    )
  })

  test_that("NA in sample data are handled correctly", {
    # This is something the user should filter out
    # TODO: docs
    # TODO: is this a state or assertion error? Probably assertion, because the state error is for validation of mpd object itself. And the mpd object isn't in a bad state, just what the user wants to do with it.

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
        clr(base = 2)

      x
    }

    test_that("linda throws if sample has NA in any fixed effect variable", {
      x <- make_test_data()

      x$sample_data$Group[1] <- NA

      expect_error(
        linda(x, fixed_effects = ~Group),
        class = "micropraxis_assertion_error",
        regexp = "Group"
      )
    })

    test_that("linda throws if sample has NA in any random effect variable", {
      x <- make_test_data()

      x$sample_data$Individual[1] <- NA

      expect_error(
        linda(x, fixed_effects = ~Group, random_effects = ~Individual),
        class = "micropraxis_assertion_error",
        regexp = "Individual"
      )
    })
  })

  test_that("linda objects have the correct class hierarchy", {
    result <- test_linda__make_mpd() |>
      clr(base = 2) |>
      linda(
        fixed_effects = ~Group,
        random_effects = NULL,
        p_adjustment_method = "BH"
      )

    expect_s3_class(result, "micropraxis_linda")
    expect_s3_class(result, "micropraxis")
  })

  test_that("linda extends the provenance chain", {
    result <- test_linda__make_mpd() |>
      clr(base = 2) |>
      linda(
        fixed_effects = ~Group,
        random_effects = NULL,
        p_adjustment_method = "BH"
      )

    expect_length(provenance(result), 3)

    expect_provenance_step(
      result,
      step = "linda",
      args = list(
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
      clr(base = 2)

    describe("without random effects", {
      it("formats a single fixed-effect coefficient", {
        y <- x |> linda(fixed_effects = ~day)

        snapshot_format(y) |> expect_snapshot()
      })

      it("formats multiple coefficients from one categorical predictor", {
        y <- x |> linda(fixed_effects = ~dose)

        snapshot_format(y) |> expect_snapshot()
      })

      it("formats coefficients from multiple fixed-effect predictors", {
        y <- x |> linda(fixed_effects = ~ day + dose)

        snapshot_format(y) |> expect_snapshot()
      })
    })

    describe("with random effects", {
      it("formats mixed-model results consistently with fixed-effect results", {
        y <- x |>
          linda(
            fixed_effects = ~ day + dose,
            random_effects = ~ 1 | subject
          )

        snapshot_format(y) |> expect_snapshot()
      })
    })

    describe("as.data.frame", {
      it("outputs tidy data frame, e.g., for ggplot2", {
        y <- x |>
          linda(
            fixed_effects = ~ day + dose,
            random_effects = ~ 1 | subject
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

    it("only works with micropraxis mpd objects", {
      y <- x |>
        dirichlet_community_estimates(replicates = 2, pseudocount = 0.5) |>
        clr(base = 2)

      expect_error(
        linda(
          y,
          fixed_effects = ~ day + dose,
          random_effects = ~ 1 | subject
        ),
        class = "micropraxis_dispatch_error"
      )
    })
  })
})

describe("LinDA log-base contract", {
  make_linda_fixture <- function() {
    # Generate the same count table each time the fixture is called.
    set.seed(20261021)
    sample_names <- paste0("sample_", seq_len(12))

    # Use 12 samples and 50 features to exercise LinDA's bias estimation.
    # Adding 1 makes every count positive, avoiding zero-replacement issues.
    input_counts <- matrix(
      stats::rpois(12 * 50, lambda = 20) + 1,
      nrow = 12,
      dimnames = list(sample_names, paste0("feature_", seq_len(50)))
    )

    # Assign six samples to each group and match their metadata by name.
    # Control is the reference level under treatment contrast coding.
    metadata <- data.frame(
      Group = factor(
        rep(c("Control", "Treatment"), each = 6),
        levels = c("Control", "Treatment")
      ),
      row.names = sample_names
    )

    # Return a count-data object ready for the transformation being tested.
    micropraxis(counts = input_counts, sample_data = metadata)
  }

  it("accepts recorded base-2 CLR, including later provenance entries", {
    # Fit supported base-2 input to obtain a reference for comparison.
    x <- clr(make_linda_fixture(), base = 2)
    original <- linda(x, fixed_effects = ~Group)

    # Add a later history entry while preserving the CLR values and record.
    # LinDA should find the CLR base earlier in the history.
    # quote() stores the call without executing it.
    with_later_step <- add_step(
      x,
      step = "review_note",
      args = list(),
      call = quote(identity(x))
    )
    result <- linda(with_later_step, fixed_effects = ~Group)

    # The extra history entry should preserve the result type and output.
    expect_s3_class(object = result, class = "micropraxis_linda")
    expect_equal(object = result$output, expected = original$output)
  })

  it("rejects natural-log and base-10 CLR before fitting", {
    # Name each case so a failure identifies the requested base.
    bases <- c("e (exp(1))" = exp(1), "10" = 10)

    for (base_name in names(bases)) {
      base <- bases[[base_name]]
      x <- clr(make_linda_fixture(), base = base)

      expect_error(
        object = linda(x, fixed_effects = ~Group),
        regexp = "recorded log base of 2",
        class = "micropraxis_state_error",
        label = sprintf(
          "linda() with CLR base %s; required: latest CLR record has base 2",
          base_name
        )
      )
    }
  })

  it("rejects CLR input when its base is not recorded", {
    x <- clr(make_linda_fixture(), base = 2)

    # Remove history to simulate an object whose CLR base is unknown.
    # The numerical values and CLR data-type label remain unchanged.
    x$provenance <- new_provenance()

    # LinDA must require a recorded base, even when the values came from log2.
    expect_error(
      object = linda(x, fixed_effects = ~Group),
      regexp = "recorded log base of 2",
      class = "micropraxis_state_error",
      label = paste(
        "linda() with an unrecorded CLR base;",
        "required: latest CLR record has base 2"
      )
    )
  })

  it("keeps rejecting input that has not been CLR transformed", {
    # Pass counts directly to exercise the existing data-type guard.
    # Adding base validation must preserve this input requirement.
    expect_error(
      object = linda(make_linda_fixture(), fixed_effects = ~Group),
      class = "micropraxis_state_error"
    )
  })
})
