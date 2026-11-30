# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Lee et al., 2015 Data
#'
#' A dataset containing the abundance table (grouped at Phylum level) and sample
#' data from a 16S study of basalts on the Dorado Outcrop.
#'
#' This is the `Lee` dataset from the DivNet package, merged to the phylum
#' level. The DivNet implementation in micropraxis
#' ([divnet_community_estimates()]) is validated against this data.
#'
#' The fields are named after the arguments of [micropraxis()], so the list can
#' be passed straight to it with `do.call(micropraxis, lee)`.
#'
#' @format A list with three fields:
#'
#' \describe{
#'
#' \item{`counts`}{A numeric matrix of read counts with 16 samples (rows) and
#' 20 phyla (columns). Row names are the sample IDs. Column names are the ID
#' of one ASV from each phylum, kept as the phylum's feature ID when the ASVs
#' were merged.}
#'
#' \item{`sample_data`}{A data frame with one row per sample, in the same order
#' as the rows of `counts`, with the sample IDs as row names. Its single
#' column, `sample_type`, is the kind of sample: `"altered"` (8 samples),
#' `"glassy"` (4), `"water"` (2), `"biofilm"` (1), or `"carbonate"` (1).}
#'
#' \item{`taxonomy`}{A data frame with one row per feature, in the same order
#' as the columns of `counts`, with the feature IDs as row names, and columns
#' `domain` and `phylum`.}
#'
#' }
#'
#' @source <https://astrobiomike.github.io/amplicon/workflow_ex>, by way of
#'   the DivNet package (<https://github.com/adw96/DivNet>).
#'
#' @examples
#' x <- do.call(micropraxis, lee)
#' x
#'
#' @references "Microbial Communities on Seafloor Basalts at Dorado Outcrop
#' Reflect Level of Alteration and Highlight Global Lithic Clades" by Lee et al.,
#' 2015, Frontiers in Microbiology.
"lee"

#' Moving Pictures Data
#'
#' A dataset containing the ASV table, sample data, and taxonomy from the
#' QIIME 2 "Moving Pictures" tutorial: 34 16S samples from the gut, tongue, and
#' left and right palms of two people, collected over 24 weeks.
#'
#' The tutorial data is a subset of the full study by Caporaso et al. Feature
#' IDs are the hashes QIIME 2 assigns to ASVs.
#'
#' The fields are named after the arguments of [micropraxis()], so the list can
#' be passed straight to it with `do.call(micropraxis, moving_pictures)`.
#'
#' @format A list with three fields:
#'
#' \describe{
#'
#' \item{`counts`}{A numeric matrix of read counts with 34 samples (rows) and
#' 770 ASVs (columns). Row names are the sample IDs and column names the
#' feature IDs.}
#'
#' \item{`sample_data`}{A data frame with one row per sample, in the same order
#' as the rows of `counts`, with the sample IDs as row names, and columns:
#'   \describe{
#'     \item{`barcode_sequence`}{The sample's sequencing barcode.}
#'     \item{`body_site`}{Where the sample was taken: `"gut"`, `"tongue"`,
#'       `"left palm"`, or `"right palm"`.}
#'     \item{`year`, `month`, `day`}{The collection date.}
#'     \item{`subject`}{The person sampled: `"subject-1"` or `"subject-2"`.}
#'     \item{`reported_antibiotic_usage`}{Whether the subject reported recent
#'       antibiotic use: `"Yes"` or `"No"`.}
#'     \item{`days_since_experiment_start`}{Days from the start of the study
#'       to collection, from 0 to 168.}
#'   }
#' }
#'
#' \item{`taxonomy`}{A data frame with one row per feature, in the same order
#' as the columns of `counts`, with the feature IDs as row names, and columns
#' `kingdom`, `phylum`, `class`, `order`, `family`, `genus`, and `species`.
#' Ranks the classifier left unassigned are `NA`.}
#'
#' }
#'
#' @source <https://amplicon-docs.qiime2.org/en/stable/tutorials/moving-pictures/>
#'
#' @references Caporaso, J. G., Lauber, C. L., Costello, E. K., et al. (2011).
#' "Moving pictures of the human microbiome". Genome Biology, 12(5), R50.
#' \doi{10.1186/gb-2011-12-5-r50}
#'
#' @examples
#' x <- do.call(micropraxis, moving_pictures)
#' x
"moving_pictures"
