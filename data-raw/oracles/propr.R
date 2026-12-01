# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Computes the propr phi_s ("phs") values that symmetric_phi() is checked
# against, and writes them, with the counts they were computed from, to
# tests/testthat/fixtures/propr/. Run it with `just generate_propr_oracle`.
#
# Only the phi_s values are written. They involve no randomness, so they can be
# compared exactly. The false discovery rates depend on how each package draws
# its permutations from the random number generator, so they cannot.
#
# propr does its own CLR from the counts, so the tests check the whole path from
# counts to phi_s, not only the last step.

local_lib <- file.path("data-raw", "oracles", ".lib")
dir.create(local_lib, showWarnings = FALSE)

# Version 5.1.8
pak::pkg_install(
  "tpq/propr@60bd9dad10ebddf03fb3b4c473453934e4586509",
  lib = local_lib
)

output_directory <- file.path("tests", "testthat", "fixtures", "propr")

feature_ids <- paste0("asv_", 1:5)

# No zeros: propr replaces zeros with 1 before the CLR, which symmetric_phi()
# leaves to the user, so counts with zeros would not compare like for like.
counts <- matrix(
  # fmt: skip
  c(
    52, 13,  7, 88, 21,
    47, 18,  9, 95, 17,
    60, 11,  6, 79, 25,
    12, 45, 33, 20, 61,
    30, 22, 41,  9, 70,
     8, 60, 28, 35, 44,
    70,  9, 50,  5, 15,
    66, 12, 47,  7, 18
  ),
  nrow = 8,
  byrow = TRUE,
  dimnames = list(sprintf("sample_%02d", 1:8), feature_ids)
)

phs <- withr::with_libpaths(
  local_lib,
  action = "prefix",
  {
    stopifnot(packageVersion("propr") == "5.1.8")

    result <- suppressMessages(
      propr::propr(counts, metric = "phs", ivar = "clr", p = 0)
    )
    propr::getMatrix(result)
  }
)

stopifnot(identical(dimnames(phs), list(feature_ids, feature_ids)))

dir.create(output_directory, showWarnings = FALSE, recursive = TRUE)

# Writes a matrix as a tab-separated table whose first column holds the row
# names. %.17g round-trips every double exactly.
write_matrix <- function(x, id_column, path) {
  formatted <- x
  formatted[] <- sprintf("%.17g", x)
  table <- data.frame(rownames(x), formatted)
  colnames(table) <- c(id_column, colnames(x))
  utils::write.table(
    table,
    file = path,
    sep = "\t",
    quote = FALSE,
    row.names = FALSE
  )
}

write_matrix(
  counts,
  id_column = "sample_id",
  path = file.path(output_directory, "counts.tsv")
)
write_matrix(
  phs,
  id_column = "feature_id",
  path = file.path(output_directory, "symmetric_phi.tsv")
)
