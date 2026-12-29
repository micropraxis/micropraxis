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
#' | `micropraxis_proportionality` | [symmetric_phi()] | `c("micropraxis_proportionality", "micropraxis")` |
#' | `micropraxis_dataset_comparison` | [dataset_comparison()] | `c("micropraxis_dataset_comparison", "micropraxis")` |
#' | `micropraxis_taxonomy_grouping_summary` | [taxonomy_grouping_summary()] | `c("micropraxis_taxonomy_grouping_summary", "micropraxis")` |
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
#' | `micropraxis_provenance` | [provenance()] extracts it from any object above except a dataset comparison or a taxonomy grouping summary, which are reports rather than analysis steps | `c("micropraxis_provenance", "micropraxis")` |
#'
#' @section Internal objects:
#' A dataset keeps its analysis state in an internal object of class
#' `micropraxis_state`. Its class vector also ends in `micropraxis`, but it is
#' stored in an attribute rather than a field, so it is not part of the API:
#' its class and contents may change in any release.
#'
#' @section Conditions:
#' Errors, warnings and messages have their own classes, which don't end in
#' `micropraxis`. See [micropraxis_conditions].
#'
#' @name micropraxis_classes
#' @aliases micropraxis_dataset
#' @aliases micropraxis_community_estimates
#' @aliases micropraxis_divnet_community_estimates
#' @aliases micropraxis_alpha
#' @aliases micropraxis_quantified_alpha
#' @aliases micropraxis_dissimilarity
#' @aliases micropraxis_quantified_dissimilarity
#' @aliases micropraxis_pca
#' @aliases micropraxis_permanova
#' @aliases micropraxis_permdisp
#' @aliases micropraxis_linda
#' @aliases micropraxis_proportionality
#' @aliases micropraxis_dataset_comparison
#' @aliases micropraxis_taxonomy_grouping_summary
#' @aliases micropraxis_provenance
#' @keywords classes
NULL

# Shared base constructor for every data and result object. It appends the
# root class and stamps the object with the running major version, so no
# constructor can forget either. Does no validation.
#
# List elements of the result are public fields. Internal data goes in
# `attributes`, a named list of full `micropraxis_*` attribute names, which
# keeps it off the public surface and clear of attributes R itself uses.
new_micropraxis_object <- function(fields, class, attributes = list()) {
  check_internal_attribute_names(attributes)

  object <- structure(
    fields,
    class = c(class, "micropraxis"),
    micropraxis_major_version = micropraxis_major_version()
  )

  for (name in names(attributes)) {
    attr(object, name) <- attributes[[name]]
  }

  object
}

# A bad name here is always a package bug, since only constructors pass
# internal attributes. The version stamp is reserved because
# new_micropraxis_object() owns it.
check_internal_attribute_names <- function(attributes) {
  if (length(attributes) == 0L) {
    return(invisible(attributes))
  }

  attribute_names <- names(attributes)

  if (
    is.null(attribute_names) ||
      anyNA(attribute_names) ||
      !all(startsWith(attribute_names, "micropraxis_")) ||
      anyDuplicated(attribute_names) > 0L ||
      "micropraxis_major_version" %in% attribute_names
  ) {
    stop_internal(
      paste(
        "Internal attributes must have unique names starting with",
        "`micropraxis_`, other than `micropraxis_major_version`."
      ),
      context = list(attribute_names = attribute_names)
    )
  }

  invisible(attributes)
}

#' Print micropraxis objects
#'
#' @description
#' Every micropraxis object prints a short summary rather than its full
#' contents. Classes without a print method of their own list each public
#' field, the elements you can read with `$`, along with its size or value.
#' Internal attributes, such as provenance, are not shown; use [provenance()]
#' to see how an object was made.
#'
#' Use `str(unclass(x))` to see the complete underlying list.
#'
#' @return `x`, invisibly.
#'
#' @rdname print
#' @export
print.micropraxis <- function(x, ...) {
  check_object_version(x, call = quote(print(x)))

  fields <- unclass(x)

  if (length(fields) == 0L) {
    cat(sprintf("A %s object with no fields.\n", class(x)[1]))
    return(invisible(x))
  }

  field_labels <- format(paste0("$", names(fields)))
  field_summaries <- vapply(fields, format_field_summary, character(1))

  cat(
    sprintf("A %s object with fields:\n", class(x)[1]),
    paste0("  ", field_labels, "  ", field_summaries, "\n"),
    sep = ""
  )
  invisible(x)
}

# One-line summary of a field value for print.micropraxis(). Single plain
# values are shown as-is, since they are usually the answer the user wants
# (a p-value, a method name); anything larger is shown by shape only, so
# printing never floods the console.
format_field_summary <- function(value) {
  if (is.null(value)) {
    return("NULL")
  }

  if (is.data.frame(value)) {
    return(sprintf("<%d x %d data.frame>", nrow(value), ncol(value)))
  }

  if (is.matrix(value)) {
    return(sprintf("<%d x %d matrix>", nrow(value), ncol(value)))
  }

  if (inherits(value, "micropraxis")) {
    return(sprintf("<%s>", class(value)[1]))
  }

  # is.object() excludes factors, dates, and other classed vectors, whose
  # format() output would not say what kind of value they are.
  if (is.atomic(value) && length(value) == 1L && !is.object(value)) {
    if (is.character(value)) {
      return(encodeString(value, quote = "\""))
    }
    return(format(value, digits = 4L))
  }

  sprintf("<%s, length %d>", class(value)[1], length(value))
}
