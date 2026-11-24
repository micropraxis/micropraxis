# Adapted from statip (https://github.com/paulponcet/statip)
# Commit: ed5cfd7d00db470f9b32a812399f9b3c0bd7b229 (2019-11-17)
# SPDX-License-Identifier: GPL-3.0
#
# Modifications: SPDX-FileCopyrightText: 2026 micropraxis authors

# @title
# Smoothing kernels
#
# @description
# The generic function \code{kernelfun} creates
# a smoothing kernel function.
#
# @param name
# character.
# The name of the kernel to be used.
# Authorized kernels are listed in \code{\link{.kernelsList}()}.
#
# @param derivative
# logical. If \code{TRUE}, the derivative of the kernel
# is returned.
#
# @param ...
# Additional arguments to be passed to the kernel function.
#
# @return
# A function.
#
# @seealso
# \code{\link[stats]{density}} in package \pkg{stats}.
#
# @examples
# k <- kernelfun("epanechnikov")
# curve(k(x), xlim = c(-1, 1))
#

#' @noRd
kernelfun <-
  function(name, ...) {
    UseMethod("kernelfun")
  }


#' @exportS3Method kernelfun default
#' @keywords internal
#' @noRd
kernelfun.default <-
  function(name, ...) {
    stop_dispatch(
      generic = "kernelfun",
      actual_class = class(name),
      call = sys.call(-1L)
    )
  }


#' @exportS3Method kernelfun character
#' @keywords internal
#' @noRd
kernelfun.character <-
  function(name, derivative = FALSE, ...) {
    name <- match.arg(tolower(name), .kernelsList())
    kname <- if (derivative) {
      paste0(".kernel.d", name)
    } else {
      paste0(".kernel.", name)
    }
    Kfun <- function(x) {
      do.call(kname, list(x, ...))
    }
    attr(Kfun, "name") <- name
    Kfun
  }


.kernel.gaussian <-
  function(x, ...) {
    stats::dnorm(x)
  }


.kernelsList <- function() {
  c(
    "biweight",
    "chernoff",
    "cosine",
    "eddy",
    "epanechnikov",
    "gaussian",
    "optcosine",
    "rectangular",
    "triangular",
    "uniform"
  )
}
