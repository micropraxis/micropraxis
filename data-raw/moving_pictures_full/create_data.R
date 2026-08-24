# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

library(tidyverse)

dir <- file.path(here::here(), "data-raw", "moving_pictures_full")

parse_subject <- function(subject_id) {
  mapping <- c("F4" = "Subject_1", "M3" = "Subject_2")

  result <- mapping[subject_id]

  unname(result)
}

parse_body_site <- function(body_site) {
  mapping <- c(
    "feces" = "Gut",
    "L_palm" = "LeftPalm",
    "R_palm" = "RightPalm",
    "Tongue" = "Tongue"
  )

  result <- mapping[body_site]

  unname(result)
}

sample_data <- read_tsv(file.path(dir, "550_20230206-101822.txt")) |>
  filter(mislabeled == FALSE) |>
  select(
    OriginalSampleName = sample_name,
    DaysSinceExperimentStart = days_since_experiment_start,
    HostSubjectId = host_subject_id,
    BodySite = common_sample_site
  ) |>
  mutate(
    Subject = parse_subject(HostSubjectId),
    BodySite = parse_body_site(BodySite),
  ) |>
  select(-HostSubjectId) |>
  select(OriginalSampleName, Subject, BodySite, DaysSinceExperimentStart)

count_data <- read_tsv(file.path(dir, "reference-hit.tsv")) |>
  column_to_rownames("FeatureId")

keep_these_samples <- intersect(
  colnames(count_data),
  sample_data$OriginalSampleName
) |>
  sort()

# Pick only samples for which we have info
count_data <- count_data[, keep_these_samples]

sample_data <- sample_data |> filter(OriginalSampleName %in% keep_these_samples)

# Reorder so samples and features in decreasing prevalence order
count_data <- count_data[
  order(rowSums(count_data), decreasing = TRUE),
  order(colSums(count_data), decreasing = TRUE)
]

sample_data <- as.data.frame(sample_data)
rownames(sample_data) <- sample_data$OriginalSampleName
sample_data <- sample_data[colnames(count_data), ]

new_sample_names <- paste0("Sample_", seq_len(ncol(count_data)))
new_feature_names <- paste0("Feature_", seq_len(nrow(count_data)))

rownames(count_data) <- new_feature_names
colnames(count_data) <- new_sample_names

rownames(sample_data) <- new_sample_names
sample_data$OriginalSampleName <- NULL

sample_counts <- colSums(count_data)

sample_data$Size <- sample_counts[rownames(sample_data)]

moving_pictures_full <- list(
  counts = count_data,
  sample_data = sample_data
)

usethis::use_data(moving_pictures_full, overwrite = TRUE)
