# Adapted from modeest (https://github.com/paulponcet/modeest)
# Commit: a168f94460b2f5cd3d6236702354c4d152713953 (2019-11-18)
# SPDX-License-Identifier: GPL-3.0
#
# Modifications: SPDX-FileCopyrightText: 2026 micropraxis authors
#
# Changes include:
# - Using micropraxis condition system
#
# TODO: put some 'stop' calls into code paths that should not happen in our package

# @title
# Estimation of the Mode(s) or Most Likely Value(s)
#
# @description
# \code{mlv} is a generic function for estimating the mode of a univariate distribution.
# Different estimates (or methods) are provided:
# \itemize{
#   \item \code{\link{mfv}}, which returns the most frequent value(s) in a given numerical vector,
#   \item the \code{\link{Lientz}} mode estimator, which is the value minimizing the Lientz function estimate,
#   \item the Chernoff mode estimator, also called \code{\link{naive}} mode estimator,
#   which is defined as the center of the interval of given length containing the most observations,
#   \item the \code{\link{Venter}} mode estimator, including the \code{\link{shorth}}, i.e. the midpoint of the modal interval,
#   \item the \code{\link{Grenander}} mode estimator,
#   \item the half sample mode (\code{\link{HSM}}) and the half range mode (\code{\link{HRM}}), which are iterative versions of the Venter mode estimator,
#   \item \code{\link{Parzen}}'s kernel mode estimator, which is the value maximizing the kernel density estimate,
#   \item the \code{\link{Tsybakov}} mode estimator, based on a gradient-like recursive algorithm,
#   \item the \code{\link{Asselin}} de Beauville mode estimator, based on a algorithm detecting chains and holes in the sample,
#   \item the \code{\link{Vieu}} mode estimator,
#   \item the \code{\link{meanshift}} mode estimator.
# }
#
# \code{mlv} can also be used to compute the mode of a given distribution, with \code{mlv.character}.
#
# @details
# For the default method of \code{mlv}, available methods are \code{"lientz"},
# \code{"naive"}, \code{"venter"},
# \code{"grenander"}, \code{"hsm"}, \code{"parzen"},
# \code{"tsybakov"}, \code{"asselin"}, and \code{"meanshift"}.
# See the description above and the associated links.
#
# If \code{x} is of class \code{"character"} (with length > 1),
# \code{"factor"}, or \code{"integer"}, then the most frequent value found in
# \code{x} is returned using \code{\link[statip]{mfv}} from package
# \pkg{statip}.
#
# If \code{x} is of class \code{"character"} (with length 1),
# \code{x} should be one of \code{"beta"}, \code{"cauchy"}, \code{"gev"}, etc.
# i.e. a character for which a function \code{*Mode} exists
# (for instance \code{betaMode}, \code{cauchyMode}, etc.).
# See \code{\link[modeest]{distrMode}} for the available functions.
# The mode of the corresponding distribution is returned.
#
# # If \code{x} is of class \code{"density"}, the value where the density is
# # maximised is returned.
# #
# If \code{x} is of class \code{mlv.lientz}, see \code{\link[modeest]{Lientz}}
# for more details.
#
# @references
# See the references on mode estimation on the \code{\link[modeest]{modeest-package}}'s page.
#
# @param x
# numeric (vector of observations), or an object of class \code{"factor"}, \code{"integer"}, etc.
#
# @param bw
# numeric. The bandwidth to be used.
# This may have different meanings regarding the \code{method} used.
#
# @param method
# character. One of the methods available for computing the mode estimate. See 'Details'.
#
# @param na.rm
# logical. Should missing values be removed?
#
# # @param all
# # logical.
# #
# # @param abc
# # logical. If \code{FALSE} (the default), the estimate of the density function
# # is maximised using \code{\link{optim}}.
# #
# @param ...
# Further arguments to be passed to the function called for computation.
#
# @return
# A vector of the same type as \code{x}.
# Be aware that the length of this vector can be \code{> 1}.
#
# @seealso
# \code{\link[statip]{mfv}},
# \code{\link[modeest]{parzen}},
# \code{\link[modeest]{venter}},
# \code{\link[modeest]{meanshift}},
# \code{\link[modeest]{grenander}},
# # \code{\link[modeest]{hrm}},
# \code{\link[modeest]{hsm}},
# \code{\link[modeest]{lientz}},
# \code{\link[modeest]{naive}},
# \code{\link[modeest]{tsybakov}},
# \code{\link[modeest]{skewness}}
#
#
# @examples
# # Unimodal distribution
# x <- rbeta(1000,23,4)
#
# ## True mode
# betaMode(23, 4)
# # or
# mlv("beta", shape1 = 23, shape2 = 4)
#
# ## Be aware of this behaviour:
# mlv("norm") # returns 0, the mode of the standard normal distribution
# mlv("normal") # returns 0 again, since "normal" is matched with "norm"
# mlv("abnormal") # returns "abnormal", since the input vector "abrnormal"
# # is not recognized as a distribution name, hence is taken as a character
# # vector from which the most frequent value is requested.
#
# ## Estimate of the mode
# mlv(x, method = "lientz", bw = 0.2)
# mlv(x, method = "naive", bw = 1/3)
# mlv(x, method = "venter", type = "shorth")
# mlv(x, method = "grenander", p = 4)
# # mlv(x, method = "hrm", bw = 0.3)
# mlv(x, method = "hsm")
# mlv(x, method = "parzen", kernel = "gaussian")
# mlv(x, method = "tsybakov", kernel = "gaussian")
# mlv(x, method = "asselin", bw = 2/3)
# mlv(x, method = "vieu")
# mlv(x, method = "meanshift")

#' @keywords internal
#' @noRd
mlv <-
  function(x, ...) {
    UseMethod("mlv")
  }


# NOTE: we only use "meanshift" method in LinDA

#' @exportS3Method mlv default
#' @keywords internal
#' @noRd
mlv.default <-
  function(x, bw = NULL, method, na.rm = FALSE, ...) {
    if (!is.numeric(x)) {
      # linda() is the only user of mlv().
      stop_internal("argument 'x' must be numeric", call = quote(linda()))
    }
    x <- as.vector(x)

    x.na <- is.na(x)
    if (any(x.na)) {
      if (na.rm) {
        x <- x[!x.na]
      } else {
        stop_data("argument 'x' contains missing values", call = quote(linda()))
      }
    }

    x.finite <- is.finite(x)
    if (any(!x.finite)) {
      x <- x[x.finite]
    }

    if (missing(method)) {
      warn_micropraxis(
        "argument 'method' is missing. Data are supposed to be continuous.
            Default method 'shorth' is used",
        call = quote(linda())
      )
      method <- "shorth"
      #} else if (tolower(method) == "mfv") {
      #  stop("incorrect 'method' argument")
    } else if (pmatch(tolower(method), c("density", "kernel"), nomatch = 0)) {
      method <- "parzen"
    } else {
      method <- match.arg(tolower(method), .methodsList())
    }

    if (method == "lientz") {
      method <- "mlv.lientz"
    }

    do.call(method, list(x = x, bw = bw, ...)) # possibly length > 1
    #mean(theta)
  }


# Methods List ---------------------------------------------------------------

# NOTE: we only use meanshift in LinDA
.methodsList <-
  function() {
    c(
      "asselin",
      #"chernoff",
      "density",
      "discrete",
      #"devroye",
      #"ekblom",
      #"eme",
      "grenander",
      "hrm",
      "hsm",
      "kernel",
      #"kim",
      "lientz",
      #"lms",
      #"logspline", # cf. package logspline
      "meanshift",
      "mfv", # most frequent value
      #"mizoguchi",
      "naive",
      "parzen",
      #"robertson",
      "shorth",
      #"splines",
      "tsybakov",
      "venter",
      "vieu"
    )
    #"wavelet",
    #"wtp")
  }


# Meanshift ------------------------------------------------------------------

# @title
# The Meanshift mode estimator
#
# @description
# The Meanshift mode estimator.
#
# @note
# The user should preferentially call \code{meanshift} through
# \code{mlv(x, method = "meanshift", ...)}.
#
# @references
# \itemize{
#   \item Fukunaga, K. and Hostetler, L. (1975).
#   The estimation of the gradient of a density function,
#   with applications in pattern recognition.
#   \emph{IEEE Transactions on Information Theory}, \bold{21}(1):32--40.
# }
#
# @param x
# numeric. Vector of observations.
#
# @param bw
# numeric. The smoothing bandwidth to be used.
#
# @param kernel
# character. The kernel to be used. Available kernels are
# \code{"biweight"}, \code{"cosine"}, \code{"eddy"},
# \code{"epanechnikov"}, \code{"gaussian"}, \code{"optcosine"},
# \code{"rectangular"}, \code{"triangular"}, \code{"uniform"}.
# See \code{\link[stats]{density}} for more details on some of these kernels.
#
# @param par
# numeric. The initial value used in the meanshift algorithm.
#
# @param iter
# numeric. Maximal number of iterations.
#
# @param tolerance
# numeric. Stopping criteria.
#
# @return
# \code{meanshift} returns a numeric value, the mode estimate,
# with an attribute \code{"iterations"}.
# The number of iterations can be less than \code{iter}
# if the stopping criteria specified by \code{eps} is reached.
#
# @seealso
# \code{\link[modeest]{mlv}}, \code{\link[modeest]{tsybakov}}.
#
#
# @examples
# # Unimodal distribution
# x <- rweibull(100, shape = 12, scale = 0.8)
#
# ## True mode
# weibullMode(shape = 12, scale = 0.8)
#
# ## Estimate of the mode
# mlv(x, method = "meanshift", par = mean(x))
#
# @noRd
#
meanshift <-
  function(
    x,
    bw = NULL,
    kernel = "gaussian",
    par = shorth(x),
    iter = 1000,
    tolerance = sqrt(.Machine$double.eps)
  ) {
    if (is.null(bw)) {
      bw <- "nrd0"
    }
    if (is.character(bw)) {
      if (length(x) < 2L) {
        stop_data(
          "need at least 2 points to select a bandwidth automatically",
          call = quote(linda())
        )
      }
      bw <- switch(
        tolower(bw),
        nrd0 = stats::bw.nrd0(x),
        nrd = stats::bw.nrd(x),
        ucv = stats::bw.ucv(x),
        bcv = stats::bw.bcv(x),
        sj = ,
        `sj-ste` = stats::bw.SJ(x, method = "ste"),
        `sj-dpi` = stats::bw.SJ(x, method = "dpi"),
        stop_internal("unknown bandwidth rule", call = quote(linda()))
      )
    }
    s <- 0
    for (j in seq_len(iter)) {
      z <- (x - par) / bw
      k <- kernelfun(kernel)(z)
      M <- crossprod(x, k) / sum(k)
      if (is.nan(M)) {
        stop_data(
          "sum(k) is zero in the meanshift function. Change the
                         bandwidth 'bw' or the initial value 'par'.",
          call = quote(linda())
        )
      }
      th <- abs(M / par - 1)
      if (th < tolerance) {
        s <- j
        break
      }
      par <- as.vector(M)
    }
    attr(par, "iterations") <- s
    par
  }

# Venter ---------------------------------------------------------------------
#
# needed for `shorth`
# NOTE: we only use type = "shorth" for LinDA

# @title
# The Venter / Dalenius / LMS mode estimator
#
# @description
# This function computes the Venter mode estimator, also called the Dalenius,
# or LMS (Least Median Square) mode estimator.
#
# @details
# The modal interval, i.e. the shortest interval among intervals containing
# \code{k+1} observations, is first computed. (In dimension > 1, this question
# is known as a 'k-enclosing problem'.)
# The user should either give the bandwidth \code{bw} or the argument \code{k},
# \code{k} being taken equal to \code{ceiling(bw*n) - 1} if missing, so
# \code{bw} can be seen as the fraction of the observations to be considered
# for the shortest interval.
#
# If \code{type = 1}, the midpoint of the modal interval is returned.
# If \code{type = 2}, the \code{floor((k+1)/2)}th element of the modal
# interval is returned.
# If \code{type = 3} or \code{type = "dalenius"}, the median of the modal
# interval is returned.
# If \code{type = 4} or \code{type = "shorth"}, the mean of the modal interval
# is returned.
# If \code{type = 5} or \code{type = "ekblom"}, Ekblom's
# \eqn{L_{-\infty}}{L_{-infinity}} estimate is returned, see Ekblom (1972).
# If \code{type = 6} or \code{type = "hsm"}, the half sample mode (hsm) is
# computed, see \code{\link{hsm}}.
#
# @note
# The user may call \code{venter} through
# \code{mlv(x, method = "venter", ...)}.
#
# @references
# \itemize{
#   \item Dalenius T. (1965).
#   The Mode - A Negleted Statistical Parameter.
#   \emph{J. Royal Statist. Soc. A}, \emph{128}:110-117.
#
#   \item Venter J.H. (1967).
#   On estimation of the mode.
#   \emph{Ann. Math. Statist.}, \bold{38}(5):1446-1455.
#
#   \item Ekblom H. (1972).
#   A Monte Carlo investigation of mode estimators in small samples.
#   \emph{Applied Statistics}, \bold{21}:177-184.
#
#\item Rousseeuw and Leroy, 1987  #(ou bien Andrews ?)
#
#   \item Leclerc J. (1997).
#   Comportement limite fort de deux estimateurs du mode : le shorth et l'estimateur naif.
#   \emph{C. R. Acad. Sci. Paris, Serie I}, \bold{325}(11):1207-1210.
# }
#
# @param x
# numeric. Vector of observations.
#
# @param bw
# numeric. The bandwidth to be used. Should belong to (0, 1]. See 'Details'.
#
# @param k
# numeric. See 'Details'.
#
# @param iter
# numeric. Number of iterations.
#
# @param type
# numeric or character. The type of Venter estimate to be computed. See 'Details'.
#
# @param tie.action
# character. The action to take if a tie is encountered.
#
# @param tie.limit
# numeric. A limit deciding whether or not a warning is given when a tie is
# encountered.
#
# @param warn
# logical. If \code{TRUE}, a warning is thrown when a tie is encountered.
#
# @param ...
# Further arguments.
#
# @return
# A numeric value is returned, the mode estimate.
#
# @seealso
# \code{\link[modeest]{mlv}} for general mode estimation,
# \code{\link[modeest]{hsm}} for the half sample mode.
#
# @aliases Venter
#
# @examples
# library(evd)
#
# # Unimodal distribution
# x <- rgev(1000, loc = 23, scale = 1.5, shape = 0)
#
# ## True mode
# gevMode(loc = 23, scale = 1.5, shape = 0)
#
# ## Estimate of the mode
# venter(x, bw = 1/3)
# mlv(x, method = "venter", bw = 1/3)
#
# @noRd
#
venter <-
  function(
    x,
    bw = NULL,
    k,
    iter = 1,
    type = 1,
    tie.action = "mean",
    tie.limit = 0.05,
    warn = FALSE
  ) {
    ny <- length(x)

    ## Initialization
    type <- match.arg(
      tolower(as.character(type)),
      c(
        "-inf",
        "1",
        "2",
        "3",
        "dalenius",
        "4",
        "shorth",
        "5",
        "ekblom",
        "6",
        "hsm"
      )
    )
    if (type == "3") {
      type <- "dalenius"
    }
    if (type == "4") {
      type <- "shorth"
    }
    if (type == "-Inf" || type == "5") {
      type <- "ekblom"
    }
    if (type == "6") {
      type <- "hsm"
    }

    if (type == "hsm") {
      stop_internal(
        "the hsm method is not included in micropraxis",
        call = quote(linda())
      )
      # return(hsm(
      #   x = x,
      #   bw = bw,
      #   k = k,
      #   tie.action = tie.action,
      #   tie.limit = tie.limit
      # ))
    }

    if (missing(k) && !is.null(bw)) {
      if (bw <= 0 || bw > 1) {
        stop_internal(
          "argument 'bw' must belong to (0, 1]",
          call = quote(linda())
        )
      }
      k <- ceiling(bw * ny) - 1
    } else if (missing(k) & is.null(bw)) {
      if (type == "ekblom") {
        k <- 1
      } else {
        k <- ceiling(ny / 2) - 1
      }
    }

    if (k < 0 || k >= ny) {
      stop_internal(
        "argument 'k' must belong to [0, length('x'))",
        call = quote(linda())
      )
    }

    y <- sort(x)

    inf <- y[1:(ny - k)]
    sup <- y[(k + 1):ny]
    diffs <- sup - inf
    i <- which(diffs == min(diffs))

    ## Ties?
    if (length(i) > 1) {
      i <- .deal.ties(ny, i, tie.action, tie.limit, warn = warn)
    }

    ## Output
    M <- switch(
      type,
      "1" = (y[i] + y[i + k]) / 2,
      "2" = y[i + floor((k + 1) / 2)],
      "dalenius" = stats::median(y[i:(i + k)]),
      "shorth" = mean(y[i:(i + k)]),
      "ekblom" = ifelse(y[i + 2] - y[i + 1] > y[i] - y[i - 1], y[i], y[i + 1])
    )

    if (iter > 1) {
      M <- Recall(
        x = y[i:(i + k)],
        bw = (k + 1) / ny,
        iter = iter - 1,
        type = type,
        tie.action = tie.action,
        tie.limit = tie.limit
      )
    }

    #attr(M, "inf") <- y[i]
    #attr(M, "sup") <- y[i+k]
    M
  }


# @rdname venter
#
shorth <- function(x, ...) venter(x, type = "shorth", ...)

# Deal Ties ------------------------------------------------------------------

# # @author
# # Adapted from the function written by Wolfgang Huber and Ligia Pedroso Bras
# # in package \pkg{genefilter}.
# #
.deal.ties <-
  function(
    ny, # length of the data
    i, # index
    tie.action, # action to be taken
    tie.limit, # limit
    warn = FALSE
  ) {
    ## Deal with ties
    maxi <- max(i)
    mini <- min(i)
    if (maxi - mini > tie.limit * ny) {
      warn_micropraxis(
        paste(
          "encountered a tie, and the difference between minimal and
                  maximal value is > length('x') * 'tie.limit'",
          "the distribution could be multimodal",
          sep = "\n"
        ),
        call = quote(linda())
      )
    }

    ## Take the action specified in "tie.action"
    switch(
      tie.action,
      mean = mean(i),
      median = stats::median(i),
      max = maxi,
      min = mini,
      stop_internal(
        sprintf("invalid value '%s' for argument 'tie.action'", tie.action),
        call = quote(linda())
      )
    )
  }
