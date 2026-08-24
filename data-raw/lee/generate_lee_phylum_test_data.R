# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# If you're running interactively, do something like this at the end:
# detach("package:DivNet", unload = TRUE)
# But better to run as an Rscript to generate the data.

library(tidyverse)

local_lib <- file.path(here::here(), "data-raw", "lee", ".lib")
dir.create(local_lib, showWarnings = FALSE)

pak::pkg_install(
  "mooreryan/DivNet@3c5e36558da786139558731c045ef074052d45ed",
  lib = local_lib
)

withr::with_libpaths(
  local_lib,
  # Preprend the local_lib to the lib search path rather than replacing it
  action = "prefix",
  {
    library(DivNet)

    config <- list(
      BASE_TAXA_INDEX = 1,
      BOOTSTRAP_REPLICATES = 5,
      DIVNET_NCORES = 1,
      DIVNET_NETWORK = "diagonal",
      DIVNET_TUNING = "fast",
      DIVNET_X = "char",
      EM_BURN = 3,
      EM_ITER = 6,
      MC_BURN = 250,
      MC_ITER = 500,
      SEED_REPLICATES = 25,
      STEP_SIZE = 0.01,
      ZERO_REPLACEMENT_VALUE = 0.5
    )

    output_directory <- file.path(
      testthat::test_path(),
      "fixtures",
      "lee_phylum"
    )

    if (dir.exists(output_directory)) {
      unlink(output_directory, recursive = TRUE)
    }
    dir.create(output_directory, recursive = TRUE)

    data(Lee)
    stopifnot(taxa_are_rows(Lee))

    lee_phylum <- tax_glom(Lee, taxrank = "Phylum")

    count_data <- lee_phylum |>
      otu_table() |>
      as.data.frame() |>
      as.matrix()

    sample_data <- model.matrix(
      ~char,
      lee_phylum |> sample_data() |> `class<-`("data.frame")
    )[, 2:5]

    set.seed(32498723)
    seeds <- runif(n = config$SEED_REPLICATES, min = 1, max = 100000000) |>
      round()

    expected_result <- map(seq_along(seeds), function(i) {
      seed <- seeds[[i]]
      set.seed(seed)

      cat("running divnet: ", i, "of ", config$SEED_REPLICATES, "\n")

      dn <- divnet(
        lee_phylum,
        X = config$DIVNET_X,
        ncores = config$DIVNET_NCORES,
        network = config$DIVNET_NETWORK,
        base = config$BASE_TAXA_INDEX,
        B = config$BOOTSTRAP_REPLICATES,
        tuning = config$DIVNET_TUNING,
        perturbation = config$ZERO_REPLACEMENT_VALUE
      )

      data.frame(
        sample = dn$shannon |> sapply(\(x) x$estimate) |> names(),
        shannon_estimate = dn$shannon |> sapply(\(x) x$estimate),
        shannon_variance = dn$`shannon-variance`,
        i = i,
        which = "DivNet"
      )
    }) |>
      list_rbind()
    # Reset the rownames
    rownames(expected_result) <- NULL

    oracle <- list(
      config = config,
      data = list(
        count_data = count_data,
        sample_data = sample_data,
        seeds = seeds,
        expected_result = expected_result
      )
    )

    saveRDS(oracle, file = file.path(output_directory, "oracle.rds"))
  }
)
