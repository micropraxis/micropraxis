# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Classes of micropraxis objects
#'
#' @description
#' Every data and result object micropraxis creates is an S3 object. Its class
#' vector starts with the most specific class and ends with `micropraxis`.
#' Every class name except that last one has the prefix `micropraxis_`, so
#' none can collide with a class from another package.
#'
#' The class names are part of the package's API. Test for them with
#' [inherits()]:
#'
#' ```r
#' inherits(x, "micropraxis")        # any micropraxis object
#' inherits(x, "micropraxis_alpha")  # alpha diversity, quantified or not
#' ```
#'
#' Extension packages can write S3 methods for these classes, for example
#' `print.micropraxis_alpha()`.
#'
#' @section Data objects:
#'
#' | Class | Created by | Class vector |
#' |---|---|---|
#' | `micropraxis_dataset` | [micropraxis()] | `c("micropraxis_dataset", "micropraxis")` |
#' | `micropraxis_divnet_community_estimates` | [divnet_community_estimates()] | `c("micropraxis_divnet_community_estimates", "micropraxis_community_estimates", "micropraxis")` |
#'
#' `micropraxis_community_estimates` is the parent class of community
#' estimates from any method. Test for it to accept all of them.
#'
#' @section Result objects:
#'
#' | Class | Created by | Class vector |
#' |---|---|---|
#' | `micropraxis_alpha` | [shannon()] on a dataset | `c("micropraxis_alpha", "micropraxis")` |
#' | `micropraxis_quantified_alpha` | [shannon()] on DivNet community estimates | `c("micropraxis_quantified_alpha", "micropraxis_alpha", "micropraxis")` |
#' | `micropraxis_dissimilarity` | [aitchison_distance()] on a dataset | `c("micropraxis_dissimilarity", "micropraxis")` |
#' | `micropraxis_quantified_dissimilarity` | [aitchison_distance()] on DivNet community estimates | `c("micropraxis_quantified_dissimilarity", "micropraxis_dissimilarity", "micropraxis")` |
#' | `micropraxis_pca` | [pca()] | `c("micropraxis_pca", "micropraxis")` |
#' | `micropraxis_permanova` | [permanova()] | `c("micropraxis_permanova", "micropraxis")` |
#' | `micropraxis_permdisp` | [permdisp()] | `c("micropraxis_permdisp", "micropraxis")` |
#' | `micropraxis_linda` | [linda()] | `c("micropraxis_linda", "micropraxis")` |
#' | `micropraxis_proportionality` | [phis()] | `c("micropraxis_proportionality", "micropraxis")` |
#'
#' A quantified result also inherits from its unquantified class, and adds
#' variance estimates. Code written for `micropraxis_alpha` therefore accepts
#' a `micropraxis_quantified_alpha` too. To handle only one of them, test for
#' the quantified class first.
#'
#' @section Supporting objects:
#'
#' | Class | Created by | Class vector |
#' |---|---|---|
#' | `micropraxis_provenance` | [provenance()] extracts it from any object above | `c("micropraxis_provenance", "micropraxis")` |
#' | `micropraxis_state` | Part of a dataset, describing its transformations so far | `c("micropraxis_state", "micropraxis")` |
#'
#' @section Conditions:
#' Errors, warnings and messages have their own classes, which don't end in
#' `micropraxis`. See [micropraxis_conditions].
#'
#' @name micropraxis_classes
#' @aliases micropraxis_dataset micropraxis_community_estimates
#'   micropraxis_divnet_community_estimates micropraxis_alpha
#'   micropraxis_quantified_alpha micropraxis_dissimilarity
#'   micropraxis_quantified_dissimilarity micropraxis_pca micropraxis_permanova
#'   micropraxis_permdisp micropraxis_linda micropraxis_proportionality
#'   micropraxis_provenance micropraxis_state
#' @keywords classes
NULL

# Shared base constructor for every data and result object. It appends the
# root class and stamps the object with the running major version, so no
# constructor can forget either. Does no validation.
new_micropraxis_object <- function(fields, class) {
  structure(
    fields,
    class = c(class, "micropraxis"),
    micropraxis_major_version = micropraxis_major_version()
  )
}
