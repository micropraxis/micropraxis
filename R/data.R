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
#' TODO
"moving_pictures"
