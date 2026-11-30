# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Creates the moving_pictures_full list, the full Qiita study 550 behind the
# bundled `moving_pictures` subset. It is not exported with the package; it is
# saved to data-raw/moving_pictures_full/moving_pictures_full.rds (gitignored)
# and has the same shape as the bundled datasets: a list of `counts` (samples x
# features) and `sample_data`, named to match micropraxis()'s arguments.

library(tidyverse)

dir <- file.path(here::here(), "data-raw", "moving_pictures_full")

# Labels match the bundled `moving_pictures` subset, whose subject-1 and
# subject-2 are the study's F4 and M3.
parse_subject <- function(subject_id) {
  mapping <- c("F4" = "subject-1", "M3" = "subject-2")

  result <- mapping[subject_id]

  unname(result)
}

parse_body_site <- function(body_site) {
  mapping <- c(
    "feces" = "gut",
    "L_palm" = "left palm",
    "R_palm" = "right palm",
    "Tongue" = "tongue"
  )

  result <- mapping[body_site]

  unname(result)
}

sample_data <- read_tsv(file.path(dir, "550_20230206-101822.txt")) |>
  filter(mislabeled == FALSE) |>
  select(
    original_sample_name = sample_name,
    days_since_experiment_start,
    host_subject_id,
    body_site = common_sample_site
  ) |>
  mutate(
    subject = parse_subject(host_subject_id),
    body_site = parse_body_site(body_site),
  ) |>
  select(-host_subject_id) |>
  select(original_sample_name, subject, body_site, days_since_experiment_start)

count_data <- read_tsv(file.path(dir, "reference-hit.tsv")) |>
  column_to_rownames("FeatureId")

keep_these_samples <- intersect(
  colnames(count_data),
  sample_data$original_sample_name
) |>
  sort()

# Pick only samples for which we have info
count_data <- count_data[, keep_these_samples]

sample_data <- sample_data |>
  filter(original_sample_name %in% keep_these_samples)

# Some features occur only in the dropped (mislabeled or undescribed) samples.
# Remove them so micropraxis() accepts the counts without
# drop_empty_features = TRUE.
count_data <- count_data[rowSums(count_data) > 0, , drop = FALSE]

# Reorder so samples and features are in decreasing order of total count
count_data <- count_data[
  order(rowSums(count_data), decreasing = TRUE),
  order(colSums(count_data), decreasing = TRUE)
]

sample_data <- as.data.frame(sample_data)
rownames(sample_data) <- sample_data$original_sample_name
sample_data <- sample_data[colnames(count_data), , drop = FALSE]

new_sample_names <- paste0("sample_", seq_len(ncol(count_data)))
new_feature_names <- paste0("feature_", seq_len(nrow(count_data)))

rownames(count_data) <- new_feature_names
colnames(count_data) <- new_sample_names

rownames(sample_data) <- new_sample_names
sample_data$original_sample_name <- NULL

sample_counts <- colSums(count_data)

sample_data$library_size <- sample_counts[rownames(sample_data)]

# The BIOM export is features x samples; micropraxis() takes samples x
# features.
counts <- t(as.matrix(count_data))

moving_pictures_full <- list(
  counts = counts,
  sample_data = sample_data
)

saveRDS(moving_pictures_full, file.path(dir, "moving_pictures_full.rds"))
