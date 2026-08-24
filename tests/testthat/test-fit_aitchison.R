# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

test_that("fit_aitchison matches original DivNet", {
  shannon <- function(counts) {
    apply(counts, 2, function(a_sample) {
      proportions <- a_sample / sum(a_sample)
      proportions <- proportions[proportions > 0]
      -sum(proportions * log(proportions, base = exp(1)))
    })
  }

  oracle <- readRDS(file.path(
    testthat::test_path(),
    "fixtures",
    "lee_phylum",
    "oracle.rds"
  ))

  actual_result <- lapply(seq_along(oracle$data$seeds), function(seed_index) {
    seed <- oracle$data$seeds[[seed_index]]
    set.seed(seed)

    fit_aitchison_result <- suppressMessages(fit_aitchison(
      counts = oracle$data$count_data,
      covariates = oracle$data$sample_data,
      base_taxa_index = oracle$config$BASE_TAXA_INDEX,
      em_iterations = oracle$config$EM_ITER,
      em_burn = oracle$config$EM_BURN,
      step_size = oracle$config$STEP_SIZE,
      mc_iterations = oracle$config$MC_ITER,
      mc_burn = oracle$config$MC_BURN,
      zero_replacement_value = oracle$config$ZERO_REPLACEMENT_VALUE
    ))

    bootstrap_result <-
      lapply(
        seq_len(oracle$config$BOOTSTRAP_REPLICATES),
        function(bootstrap_index) {
          result <- suppressMessages(parametric_bootstrap(
            em_fitted_y = fit_aitchison_result$em_fitted_y,
            em_sigma = fit_aitchison_result$sigma_mean,
            counts = oracle$data$count_data,
            base_taxa_index = oracle$config$BASE_TAXA_INDEX,
            covariates = oracle$data$sample_data,
            em_iterations = oracle$config$EM_ITER,
            em_burn = oracle$config$EM_BURN,
            step_size = oracle$config$STEP_SIZE,
            mc_iterations = oracle$config$MC_ITER,
            mc_burn = oracle$config$MC_BURN,
            zero_replacement_value = oracle$config$ZERO_REPLACEMENT_VALUE
          ))
        }
      )

    data.frame(
      sample = rownames(oracle$data$sample_data),
      shannon_estimate = fit_aitchison_result$em_fitted_z |> shannon(),
      shannon_variance = bootstrap_result |>
        sapply(function(x) shannon(x$em_fitted_z)) |>
        apply(1, var, na.rm = TRUE),
      i = seed_index,
      which = "micropraxis"
    )
  })

  actual_result <- Reduce(rbind, actual_result)

  result <- rbind(actual_result, oracle$data$expected_result)

  test_that("shannon estimate basically matches", {
    t_test_p_values <- tapply(
      result,
      INDEX = ~sample,
      FUN = function(df) {
        t.test(
          x = df$shannon_estimate[df$which == "micropraxis"],
          y = df$shannon_estimate[df$which == "DivNet"],
          paired = TRUE
        )$p.value
      }
    )

    adjusted_p_values <- p.adjust(t_test_p_values, method = "BH")

    expect_all_gt(
      adjusted_p_values,
      threshold = 0.05,
      info = "shannon estimate: micropraxis vs. DivNet"
    )
  })

  test_that("shannon variance basically matches", {
    t_test_p_values <- tapply(
      result,
      INDEX = ~sample,
      FUN = function(df) {
        t.test(
          x = df$shannon_variance[df$which == "micropraxis"],
          y = df$shannon_variance[df$which == "DivNet"],
          paired = TRUE
        )$p.value
      }
    )

    adjusted_p_values <- p.adjust(t_test_p_values, method = "BH")

    expect_all_gt(
      adjusted_p_values,
      threshold = 0.05,
      info = "shannon variance: micropraxis vs. DivNet"
    )
  })
})
