# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# If you're running interactively, do something like this at the end:
# detach("package:DivNet", unload = TRUE)
# But better to run as an Rscript to generate the data.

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

    data(Lee)
    stopifnot(taxa_are_rows(Lee))

    lee_phylum <- tax_glom(Lee, taxrank = "Phylum")

    count_data <- lee_phylum |>
      otu_table() |>
      as.data.frame() |>
      as.matrix()

    count_data <- lee_phylum |>
      otu_table() |>
      as.data.frame() |>
      as.matrix() |>
      t()

    sample_data <- lee_phylum |>
      sample_data() |>
      `class<-`("data.frame")
    sample_data <- sample_data[, "char", drop = FALSE]
    sample_data$char <- as.character(sample_data$char)
    names(sample_data) <- "sample_type"

    # Categorical values are PascalCase, as in moving_pictures, so model term
    # names read as sample_typeGlassy. R/data.R documents the source values.
    sample_type_values <- c(
      "altered" = "Altered",
      "biofilm" = "Biofilm",
      "carbonate" = "Carbonate",
      "glassy" = "Glassy",
      "water" = "Water"
    )
    stopifnot(all(sample_data$sample_type %in% names(sample_type_values)))
    sample_data$sample_type <- unname(
      sample_type_values[sample_data$sample_type]
    )

    # Ranks below Phylum are NA after tax_glom(), so keep only the ranks the
    # features were merged at.
    taxonomy <- lee_phylum |>
      tax_table() |>
      as("matrix")
    phylum_column <- match("Phylum", colnames(taxonomy))
    taxonomy <- as.data.frame(taxonomy[, seq_len(phylum_column), drop = FALSE])
    names(taxonomy) <- tolower(names(taxonomy))
    taxonomy <- taxonomy[colnames(count_data), , drop = FALSE]

    lee <- list(
      counts = count_data,
      sample_data = sample_data,
      taxonomy = taxonomy
    )
    usethis::use_data(lee, overwrite = TRUE)
  }
)
