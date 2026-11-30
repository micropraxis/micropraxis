# Adapted from zCompositions (https://github.com/Japal/zCompositions)
# Commit: e1acb7fb388badeca69de297a655a75e2ca71121 (2026-04-18)
# SPDX-License-Identifier: GPL-2.0-or-later
#
# Modifications
# SPDX-FileCopyrightText: 2026 micropraxis authors
# SPDX-License-Identifier: GPL-3.0
#
# Changes include:
# - Reformatting with Air
# - Fixing lintr issues
# - Using micropraxis condition system
# - Replace cat with message
#

# X: rows = samples, columns = features
#
#' @keywords internal
#' @noRd
cmultRepl <- function(
  X,
  label = 0,
  method = c("GBM", "SQ", "BL", "CZM", "user"),
  output = c("prop", "p-counts"),
  frac = 0.65,
  threshold = 0.5,
  adjust = TRUE,
  t = NULL,
  s = NULL,
  z.warning = 0.8,
  z.delete = TRUE,
  suppress.print = FALSE,
  delta = NULL,
  call
) {
  # TODO: replace all conditions with the micropraxis conditions.

  if (any(X < 0, na.rm = TRUE)) {
    stop_assertion("X contains negative values", call = call)
  }
  if (is.vector(X) || is.character(X) || (nrow(X) == 1)) {
    stop_assertion("X must be a data matrix", call = call)
  }
  if (!is.na(label)) {
    if (!any(X == label, na.rm = TRUE)) {
      stop_assertion(
        paste("Label", label, "was not found in the data set"),
        call = call
      )
    }
    if (label != 0 && any(X == 0, na.rm = TRUE)) {
      stop_assertion(
        "Zero values not labelled as count zeros were found in the data set",
        call = call
      )
    }
    if (any(is.na(X))) {
      stop_assertion(
        paste(
          "NA values not labelled as count zeros were found in the data set"
        ),
        call = call
      )
    }
  }

  if (is.na(label)) {
    if (any(X == 0, na.rm = TRUE)) {
      stop_assertion(
        "Zero values not labelled as count zeros were found in the data set",
        call = call
      )
    }
    if (!any(is.na(X), na.rm = TRUE)) {
      stop_assertion(
        paste("Label", label, "was not found in the data set"),
        call = call
      )
    }
  }

  if (!missing("delta")) {
    warn_micropraxis(
      "The delta argument is deprecated, use frac instead: frac has been set equal to delta.",
      call = call
    )
    frac <- delta
  }

  X <- as.data.frame(X, stringsAsFactors = TRUE)

  X[X == label] <- NA

  checkNumZerosCol <- apply(X, 2, function(x) sum(is.na(x)))

  if (any(checkNumZerosCol / nrow(X) > z.warning)) {
    cases <- which(checkNumZerosCol / nrow(X) > z.warning)
    if (z.delete == TRUE) {
      if (length(cases) > (ncol(X) - 2)) {
        stop_assertion(
          paste(
            "Almost all columns contain >",
            z.warning * 100,
            "% zeros/unobserved values (see arguments z.warning and z.delete).",
            sep = ""
          ),
          call = call
        )
      }
      X <- X[, -cases]
      action <- "deleted"

      warn_micropraxis(
        paste(
          "Column no. ",
          cases,
          " containing >",
          z.warning * 100,
          "% zeros/unobserved values ",
          action,
          " (see arguments z.warning and z.delete).\n",
          sep = ""
        ),
        call = call
      )
    } else {
      action <- "found"
      warn_micropraxis(
        paste(
          "Column no. ",
          cases,
          " containing >",
          z.warning * 100,
          "% zeros/unobserved values ",
          action,
          " (see arguments z.warning and z.delete. Check out with zPatterns()).\n",
          sep = ""
        ),
        call = call
      )
    }
  }

  checkNumZerosRow <- apply(X, 1, function(x) sum(is.na(x)))
  if (any(checkNumZerosRow / ncol(X) > z.warning)) {
    cases <- which(checkNumZerosRow / ncol(X) > z.warning)
    if (z.delete == TRUE) {
      if (length(cases) > (nrow(X) - 2)) {
        stop_assertion(
          paste(
            "Almost all rows contain >",
            z.warning * 100,
            "% zeros/unobserved values (see arguments z.warning and z.delete).",
            sep = ""
          ),
          call = call
        )
      }
      X <- X[-cases, ]
      action <- "deleted"

      warn_micropraxis(
        paste(
          "Row no. ",
          cases,
          " containing >",
          z.warning * 100,
          "% zeros/unobserved values ",
          action,
          " (see arguments z.warning and z.delete).\n",
          sep = ""
        ),
        call = call
      )
    } else {
      action <- "found"
      warn_micropraxis(
        paste(
          "Row no. ",
          cases,
          " containing >",
          z.warning * 100,
          "% zeros/unobserved values ",
          action,
          " (see arguments z.warning and z.delete. Check out with zPatterns()).\n",
          sep = ""
        ),
        call = call
      )
    }
  }

  N <- nrow(X)
  D <- ncol(X)
  n <- apply(X, 1, sum, na.rm = TRUE)

  # Determining t and s

  method <- match.arg(method)
  output <- match.arg(output)

  if (method != "CZM") {
    if (method == "user") {
      t <- t
    } else {
      alpha <- matrix(0, nrow = N, ncol = D)
      for (i in 1:N) {
        alpha[i, ] <- apply(X, 2, function(x) sum(x[-i], na.rm = TRUE))
      }
      t <- alpha / rowSums(alpha)
      if ((method == "GBM") && (any(t == 0))) {
        stop_assertion(
          "GBM method: not enough information to compute t hyper-parameter,
                                                probably there are columns with < 2 positive values.",
          call = call
        )
      }
    }
    s <- switch(
      method,
      GBM = 1 / apply(t, 1, function(x) exp(mean(log(x)))),
      SQ = sqrt(n),
      BL = D,
      user = s
    )
    repl <- t * (s / (n + s))
  }

  if (method == "CZM") {
    repl <- frac * matrix(1, ncol = D, nrow = N) * (threshold / n)
  }

  # Multiplicative replacement on the closed data

  n_sums <- rowSums(X, na.rm = TRUE)
  X2 <- X / n_sums

  colmins <- apply(X2, 2, min, na.rm = TRUE)
  adjusted <- 0

  for (i in 1:N) {
    row_na <- is.na(X2[i, ])

    if (any(row_na)) {
      z <- which(row_na)
      X2[i, z] <- repl[i, z]

      if (adjust == TRUE) {
        violators <- X2[i, z] > colmins[z]
        if (any(violators)) {
          f <- which(violators)
          X2[i, z[f]] <- frac * colmins[z[f]]
          adjusted <- adjusted + length(f)
        }
      }
      # Adjust the non-missing values proportionally
      X2[i, -z] <- (1 - sum(X2[i, z])) * X2[i, -z]
    }
  }

  # Rescale to p-counts if required

  if (output == "p-counts") {
    for (i in 1:N) {
      if (any(is.na(X[i, ]))) {
        zero <- which(is.na(X[i, ]))
        pos <- setdiff(1:D, zero)[1]
        X[i, zero] <- (X[i, pos] / X2[i, pos]) * X2[i, zero]
      }
    }
    res <- X
  } else {
    res <- X2
  }

  if (suppress.print == FALSE) {
    if ((adjust == TRUE) && (adjusted > 0)) {
      message(paste("No. adjusted imputations: ", adjusted, "\n"))
    }
  }
  as.data.frame(res, stringsAsFactors = TRUE)
}

# `call` is the user's call to replace_zeros_bayesian_multiplicative(), which
# the conditions name.
cmultRepl_gbm <- function(sample_by_feature_counts, call) {
  # Note that not all of these args are actually used for GBM, but we do
  # everything explicitly for clarity.
  result <- cmultRepl(
    # samples X features count matrix
    X = sample_by_feature_counts,
    # label used to denote count zeros in X
    label = 0,
    # Geometric Bayesian multiplicative
    method = "GBM",
    # Output pseudocounts
    output = "p-counts",
    # Used by GBM through `adjust`: an imputed proportion above its feature's
    # smallest observed proportion is lowered to `frac` times that proportion.
    # (CZM also uses it for the replacement value itself.)
    frac = 0.65,
    # Ignored for GBM, only applicable to CZM
    threshold = 0.5,
    # whether imputed proportions falling above the lowest estimated probability
    # for a multinomial part must be adjusted or not
    adjust = TRUE,
    # t hyper-param of Dirichlet prior distribution for each count vector (row)
    # in X. Setting it to NULL means the function will calculate it.
    t = NULL,
    # s hyper-param of Dirichlet prior distribution for each count vector (row)
    # in X. Setting it to NULL means the function will calculate it.
    s = NULL,
    # Threshold used to identify individual rows or columns
    # including an excess of zeros/unobserved values (to be specify
    # in proportions, default ‘z.warning=0.8’)
    #
    # Set to some silly large value that will never trigger the warning, and so
    # never trigger the deletion. We don't want implicit data clean up to
    # happen.
    z.warning = 9999,
    # If set to ‘TRUE’, rows/columns identified by
    # ‘z.warning’ are omitted in the imputed data set. Otherwise,
    # the function stops in error when rows/columns are identified
    # by ‘z.warning’ (default ‘z.delete=TRUE’).
    z.delete = TRUE,
    # The only feedback is a count of adjusted imputations, which is a routine
    # part of the method and nothing the user can act on. The adjustment is
    # documented in replace_zeros_bayesian_multiplicative() instead.
    suppress.print = TRUE,
    call = call
  )

  as.matrix(result)
}
