# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' @details Start with [micropraxis()], which bundles a
#' count table with its sample data and taxonomy into a dataset. The package's
#' functions take and return these objects, check that each step suits the
#' data's current state, and record every step in its [provenance()].
#'
#' Useful entry points:
#' - `vignette("package_overview", package = "micropraxis")` for a tour of a
#'   typical analysis.
#' - `vignette("reproducibility_versioning", package = "micropraxis")` for what
#'   version numbers promise and how to pin a version.
#' - [micropraxis_classes] and [micropraxis_conditions] for the classes of
#'   returned objects and of errors, warnings, and messages.
#'
#' @seealso
#' Useful links:
#' - [GitHub Repo](https://github.com/micropraxis/micropraxis)
#' - Please report any bugs on our [issue tracker](https://github.com/micropraxis/micropraxis/issues). Thanks!
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @useDynLib micropraxis, .registration = TRUE
#' @import Rcpp
## usethis namespace: end
NULL

# Startup messages belong in .onAttach(), not .onLoad(), which runs whenever
# the namespace is loaded, for example by another package importing
# micropraxis (see "Good practice" in ?.onAttach).
.onAttach <- function(libname, pkgname) {
  check_compiler_optimization()
}
