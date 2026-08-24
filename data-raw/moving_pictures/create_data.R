# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Creates the `moving_pictures` list dataset bundled with the package.
# Source: QIIME 2 "Moving Pictures" tutorial
# (https://amplicon-docs.qiime2.org/en/stable/tutorials/moving-pictures/)
#
# See download_and_export.sh for the raw qza data

dir <- file.path(here::here(), "data-raw", "moving_pictures")

# =============================================================================
# Load raw data files
# =============================================================================

# Phylogenetic tree in Newick format (read as a raw string for now)
rooted_tree <- readLines(file.path(dir, "rooted_tree.nwk"))

# Sample metadata: one row per sample, SampleId promoted to rownames
sample_data <- read.table(
  file.path(dir, "sample_metadata.tsv"),
  sep = "\t",
  header = TRUE
)
rownames(sample_data) <- sample_data$SampleId
sample_data$SampleId <- NULL

# OTU/ASV count table: features as rows, samples as columns
counts <- read.table(
  file.path(dir, "table.tsv"),
  sep = "\t",
  header = TRUE
)
rownames(counts) <- counts$FeatureID
counts$FeatureID <- NULL
# We need sample X counts
counts <- t(counts)

# Raw taxonomy strings (semicolon-delimited rank assignments from QIIME 2)
taxonomy_raw <- read.table(
  file.path(dir, "taxonomy.tsv"),
  sep = "\t",
  header = TRUE
)
rownames(taxonomy_raw) <- taxonomy_raw$FeatureID
taxonomy_raw$FeatureID <- NULL

# =============================================================================
# Parse taxonomy strings into a tidy data frame
# =============================================================================

# Single-letter code -> full rank name mapping (QIIME 2 / Greengenes convention)
rank_codes <- c(
  k = "Kingdom",
  p = "Phylum",
  c = "Class",
  o = "Order",
  f = "Family",
  g = "Genus",
  s = "Species"
)

# Full rank name -> expected prefix (used for validation and stripping)
rank_prefix <- c(
  Kingdom = "k__",
  Phylum = "p__",
  Class = "c__",
  Order = "o__",
  Family = "f__",
  Genus = "g__",
  Species = "s__"
)

# explicit order; preserved throughout
all_ranks <- names(rank_prefix)

# Parse one semicolon-delimited taxon string into a named character vector.
# Returns NA for any rank absent from the string, ensuring rectangular output.
parse_taxon <- function(taxon_str) {
  parts <- trimws(strsplit(taxon_str, ";")[[1]])
  # greedy: "sc__" won't match "s"
  codes <- sub("^([a-z]+)__.*", "\\1", parts)
  keep <- codes %in% names(rank_codes)
  result <- setNames(parts[keep], rank_codes[codes[keep]])
  out <- setNames(rep(NA_character_, length(all_ranks)), all_ranks)
  out[names(result)] <- result
  out
}

tax_df <- as.data.frame(
  do.call(rbind, lapply(taxonomy_raw$Taxon, parse_taxon)),
  stringsAsFactors = FALSE
)
rownames(tax_df) <- rownames(taxonomy_raw)

# Validate: every non-NA value must start with the expected rank prefix
for (rank in all_ranks) {
  non_na <- tax_df[[rank]][!is.na(tax_df[[rank]])]
  bad <- non_na[!startsWith(non_na, rank_prefix[[rank]])]
  if (length(bad) > 0) {
    stop(sprintf(
      "'%s' contains values not starting with '%s':\n  %s",
      rank,
      rank_prefix[[rank]],
      paste(head(bad, 3), collapse = "\n  ")
    ))
  }
}

# Drop Species column if no feature has an actual species assignment (only "s__")
species_vals <- sub("^s__", "", tax_df$Species)
if (all(is.na(tax_df$Species) | trimws(species_vals) == "")) {
  tax_df$Species <- NULL
  message("Species column dropped: no non-empty species assignments found.")
}

# Strip rank prefixes (e.g. "k__Bacteria" -> "Bacteria") for clean display
for (rank in names(tax_df)) {
  tax_df[[rank]] <- sub(paste0("^", rank_prefix[[rank]]), "", tax_df[[rank]])
}

# =============================================================================
# Bundle and save
# =============================================================================

moving_pictures <- list(
  counts = counts,
  sample_data = sample_data,
  taxonomy = tax_df,
  rooted_tree = rooted_tree
)

usethis::use_data(moving_pictures, overwrite = TRUE)
