test_that("this linda impl matches original", {
  # See _create_test_data folder for creating this data.
  linda_00_input <- readRDS(test_path("test_data", "linda_00_input.rds"))
  linda_00_output <- readRDS(test_path("test_data", "linda_00_output.rds"))

  x <- microverse.kernel::mvd(
    t(linda_00_input$otus),
    linda_00_input$metadata
  ) |>
    microverse.kernel::clr(base = 2)

  result <- microverse.kernel::linda(
    x,
    fixed_effects = "~ Smoke + Sex",
    random_effects = "~ 1 | SubjectID",
    winsorization_cutoff = NULL,
    p_adjustment_method = "BH"
  )

  # To check p value cutoff. This is the same value as in the test oracle.
  alpha_cutoff <- 0.1

  # We manually check the results since they won't all be the same, and
  # different things are allowed to be different amounts of "the same".

  # NOTE: the degrees of freedom (df) won't be the same as they use different estimation methods.

  # Variables should be the same
  expect_equal(result$variables, linda_00_output$variables)

  # Fit diagnostics should be the same
  expect_equal(result$fit.diagnostics, linda_00_output$fit.diagnostics)

  # Bias estimates should be quite close
  expect_equal(result$bias, linda_00_output$bias, tolerance = 1e-5)

  # Smokey output

  # Whether to reject or not should be the same
  smokey_reject <- result$output$Smokey$padj <= alpha_cutoff
  expect_equal(
    smokey_reject,
    linda_00_output$output$Smokey$reject
  )

  # Some aspects of the results should be very similar regardless of the
  # difference in df estimation.
  expect_equal(
    result$output$Smokey$baseMean,
    linda_00_output$output$Smokey$baseMean,
    tolerance = 1e-5
  )
  expect_equal(
    result$output$Smokey$log2FoldChange,
    linda_00_output$output$Smokey$log2FoldChange,
    tolerance = 1e-5
  )
  expect_equal(
    result$output$Smokey$lfcSE,
    linda_00_output$output$Smokey$lfcSE,
    tolerance = 1e-5
  )
  expect_equal(
    result$output$Smokey$stat,
    linda_00_output$output$Smokey$stat,
    tolerance = 1e-5
  )

  # p-values will be less similar, though still pretty similar!
  expect_equal(
    result$output$Smokey$pvalue,
    linda_00_output$output$Smokey$pvalue,
    tolerance = 1e-3
  )

  # The adjusted p-values are a bit further apart, because of the df estimation
  # used in lmerTest.
  expect_equal(
    result$output$Smokey$padj,
    linda_00_output$output$Smokey$padj,
    tolerance = 1e-2
  )

  # Sexmale output (same tests as for Smokey)

  # Whether to reject or not sure be the same
  sexmale_reject <- result$output$Sexmale$padj <= alpha_cutoff
  expect_equal(
    sexmale_reject,
    linda_00_output$output$Sexmale$reject
  )

  # Some aspects of the results should be very similar regardless of the
  # difference in df estimation.
  expect_equal(
    result$output$Sexmale$baseMean,
    linda_00_output$output$Sexmale$baseMean,
    tolerance = 1e-5
  )
  expect_equal(
    result$output$Sexmale$log2FoldChange,
    linda_00_output$output$Sexmale$log2FoldChange,
    tolerance = 1e-5
  )
  expect_equal(
    result$output$Sexmale$lfcSE,
    linda_00_output$output$Sexmale$lfcSE,
    tolerance = 1e-5
  )
  expect_equal(
    result$output$Sexmale$stat,
    linda_00_output$output$Sexmale$stat,
    tolerance = 1e-5
  )

  # p-values will be less similar, though still pretty similar!
  expect_equal(
    result$output$Sexmale$pvalue,
    linda_00_output$output$Sexmale$pvalue,
    tolerance = 1e-3
  )

  # The adjusted p-values are a bit further apart, because of the df estimation
  # used in lmerTest.
  expect_equal(
    result$output$Sexmale$padj,
    linda_00_output$output$Sexmale$padj,
    tolerance = 1e-2
  )
})

# test_that("this linda impl matches original", {
#   # See _create_test_data folder for creating this data.
#   linda_00_input <- readRDS(test_path("test_data", "linda_00_input.rds"))
#   linda_00_output <- readRDS(test_path("test_data", "linda_00_output.rds"))

#   x <- microverse.kernel::mvd(
#     t(linda_00_input$otus),
#     linda_00_input$metadata
#   ) |>
#     microverse.kernel::clr(base = 2)

#   result <- microverse.kernel::linda(
#     x,
#     fixed_effects = "~ Smoke + Sex",
#     random_effects = "~ 1 | SubjectID",
#     winsorization_cutoff = NULL,
#     p_adjustment_method = "BH",
#     alpha = 0.1
#   )

#   expect_true(TRUE)
# })
