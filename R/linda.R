# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors
#
# This code is based on the implementation presented MicrobiomeStat
# (https://github.com/cafferychen777/MicrobiomeStat), file R/linda.R, git
# commit: 7d68c1790b49661291e450ad5f73557b485b0f43 (2026-02-03), which is
# licensed under GPL-3, and the manuscript "LinDA: linear models for
# differential abundance analysis of microbiome compositional data" (Zhou et
# al., 2022) (doi: 10.1186/s13059-022-02655-5).
#
# The main changes include getting it to work with `mpd` objects, vendoring
# modeest functionality, switching from lmerTest to nlme package to reduce
# dependencies, and removing the parallel option.

# This function is taken exactly from the MicrobiomeStat package. See copyright
# info above.
winsor.fun <- function(Y, quan, feature.dat.type) {
  # Apply Winsorization based on data type
  # Using switch for mutually exclusive conditions
  switch(
    feature.dat.type,
    count = {
      # For count data: normalize, winsorize, then scale back
      N <- colSums(Y)
      P <- t(t(Y) / N)
      cut <- apply(P, 1, stats::quantile, quan)
      Cut <- matrix(rep(cut, ncol(Y)), nrow(Y))
      ind <- P > Cut
      P[ind] <- Cut[ind]
      Y <- round(t(t(P) * N))
    },
    proportion = {
      # For proportion data: winsorize directly
      cut <- apply(Y, 1, stats::quantile, quan)
      Cut <- matrix(rep(cut, ncol(Y)), nrow(Y))
      ind <- Y > Cut
      Y[ind] <- Cut[ind]
    }
    # For "other": no winsorization needed, Y unchanged
  )

  return(Y)
}

# Adapted from the MicrobiomeStat package. See copyright info above.
#
# Here, features are rows, and samples are columns.
winsorize_counts <- function(counts, winsorization_quantile) {
  Y <- counts
  # For count data: normalize, winsorize, then scale back
  N <- colSums(Y)
  P <- t(t(Y) / N)
  cut <- apply(P, 1, stats::quantile, winsorization_quantile)
  Cut <- matrix(rep(cut, ncol(Y)), nrow(Y))
  ind <- P > Cut
  P[ind] <- Cut[ind]
  Y <- round(t(t(P) * N))
  Y
}

# Adapted from the MicrobiomeStat package. See copyright info above.
#
# Here, features are rows, and samples are columns.
winsorize_proportions <- function(proportions, winsorization_quantile) {
  Y <- proportions
  # For proportion data: winsorize directly
  cut <- apply(Y, 1, stats::quantile, winsorization_quantile)
  Cut <- matrix(rep(cut, ncol(Y)), nrow(Y))
  ind <- Y > Cut
  Y[ind] <- Cut[ind]

  Y
}

#' TODO
#'
#' @param x TODO
#'
#' @param outlier_percentage The expected percentage of outliers. These outliers
#' will be winsorized.  For reference, the default used in LinDA is 0.03.
#'
winsorize <- function(x, outlier_percentage) {
  validate_mpd(x)

  assert_data_type(x, allowed = c("counts", "proportions"), call = "winsorize")

  refute_winsorized(x$state, "winsorize")

  refute_user_replaced_zeros(x$state, "winsorize")

  # TODO: check if counts or proportions. For now, pretend all are counts.
  y <- winsorize_counts(
    # Internal count table for mpd is samples X features. So it must be
    # transposed.
    counts = t(x$counts),
    winsorization_quantile = 1 - outlier_percentage
  )

  x$counts <- t(y)

  x$state$winsorized <- TRUE

  x <- add_step(
    x,
    step = "winsorize",
    args = list(outlier_percentage = outlier_percentage)
  )

  audit_mpd(x)
}

# Given how the current linda code works, this _should_ be all we need to
# process the output from lme such that it behaves like the output from
# lmerTest.
#
# TODO: the df will be a little different between the two analyses, and what is
# reported as the df for the intercept will be quite different, but their
# t-values are close enough.
lme_coef_to_lmerTest_coef <- function(lme_coef) {
  expected_colnames <- c("Value", "Std.Error", "DF", "t-value", "p-value")
  if (!all.equal(colnames(lme_coef), expected_colnames)) {
    stop_internal("lme coefficients didn't have the expected colnames")
  }

  new_colnames <- c("Estimate", "Std. Error", "df", "t value", "Pr(>|t|)")

  colnames(lme_coef) <- new_colnames

  lme_coef
}

# Get all the variable names from a formula. Assumes they look something like
# this:
#
#   fixed_effects = "~ Smoke + Sex",
#   random_effects = "~ 1 | SubjectID",
#
# which are the ones from the test file.
#
# Only fixed effects are required. Pass NULL for random effects if there are
# none.
#
all_variables <- function(fixed_effects, random_effects) {
  if (is.null(random_effects)) {
    all.vars(stats::as.formula(fixed_effects))
  } else {
    c(
      all.vars(stats::as.formula(fixed_effects)),
      all.vars(stats::as.formula(random_effects))
    )
  }
}

check_all_variables <- function(allvars, sample_data_names) {
  missing_vars <- setdiff(allvars, sample_data_names)
  if (length(missing_vars) > 0) {
    stop_assertion(
      "The following variables are not present in the sample data: ",
      paste(missing_vars, collapse = ", ")
    )
  }
}

#' Linear (Lin) model for differential abundance (DA) analysis
#'
#' @param x An `mpd` object
#'
#' @param fixed_effects A formula specifying fixed effects of the model
#'
#' @param random_effects A formula specifying any random effects of the model.
#' Pass \code{NULL} if you don't have any random effects in your model. (Default
#' \code{NULL})
#'
#' @param winsorization_cutoff A numeric value between 0 and 1; Winsorization
#' cutoff (percentile) for the feature table, e.g., 0.03. If NULL, the
#' Winsorization process will not be conducted. (TODO move this out of the
#' function.)
#'
#' @param p_adjustment_method Character; p-value adjusting approach. See R
#' function p.adjust. Default is 'BH'.
#'
#' @references doi: 0.1186/s13059-022-02655-5
#'
#' @export
#'
linda <- function(
  x,
  fixed_effects,
  random_effects = NULL,
  # TODO: move this process out and do it as a preprocessing step.
  winsorization_cutoff = 0.03,
  p_adjustment_method = "BH"
) {
  validate_mpd(x)

  assert_data_type(x, allowed = "clr", call = "aitchison_distance")

  # TODO: check the winsorization_cutoff arg

  # Here are a bunch of to dos that the original code does. Many of these will
  # be handled in earier steps in this package, but I'm putting them all down
  # here so that we can ensure we have something implemented to take care of
  # them all.
  #
  # TODO: remove samples with NA values in any of the variables of the formula (we throw in this function)
  # TODO: remove samples with zero total (handle this in filtering functions)
  # TODO: Filter features based on prevalence, mean abundance, and maximum abundance (handle in filtering functions)
  # TODO: early return if all features were filtered out (handle in filtering functions)
  # TODO: Warn about features with less than 3 nonzero values (handle in filtering functions and on mpd creation)

  # Set up the original variable names as the original linda function for now.
  feature.dat <- t(x$counts)
  meta.dat <- x$sample_data

  # Extract all variables from the formulas
  allvars <- all_variables(
    fixed_effects = fixed_effects,
    random_effects = random_effects
  )
  # TODO: this should probably be renamed to check presence or something
  check_all_variables(
    allvars = allvars,
    sample_data_names = colnames(meta.dat)
  )

  # LinDA doesn't allow samples to have NA values in any of the variables
  # included in the formulas
  bad_cols <- columns_with_na_values(meta.dat[, allvars, drop = FALSE])
  if (length(bad_cols) > 0) {
    msg <- paste(
      "NA values found in columns:",
      paste(bad_cols, collapse = ", "),
      "\nPlease remove or impute these values before running linda."
    )
    stop_assertion(msg)
  }

  # TODO: this Z data frame will have weird colnames. Not sure if it's important to fix or not.
  # TODO: the original linda code doesn't use the drop = FALSE thing, so single variable formulas will make vectors here. Is that an issue?
  Z <- as.data.frame(meta.dat[, allvars])

  # Filter samples: remove samples with NA values in any of the variables
  keep.sam <- which(rowSums(is.na(Z)) == 0)
  Y <- feature.dat[, keep.sam]
  Z <- as.data.frame(Z[keep.sam, ])
  names(Z) <- allvars

  n <- ncol(Y)
  m <- nrow(Y)

  # This is a dummy value that keeps all taxa. The original allows a lot of
  # filtering, and this values is also used downstream.
  keep.tax <- rep(TRUE, times = nrow(Y))

  # This seems pointless, and in a way it is. The original code had Y meaning
  # the counts/proportions, and W meaning the CLR transformed values. We don't
  # have counts at all, so just set the CLR values to W. Eventually, this will
  # be cleaned up.
  #
  # this needs to be transposed ... see 393 of microbiome_stat_lindr.R
  W <- t(Y)

  # Scale numerical variables in the sample_data
  ind <- sapply(1:ncol(Z), function(i) is.numeric(Z[, i]))
  Z[, ind] <- scale(Z[, ind])

  # TODO: oops...we can't do this here as we assume user will have already done
  # this if that's what they want to do.
  #
  # Apply Winsorization to handle outliers if specified
  # if (!is.null(winsorization_cutoff)) {
  #   Y <- winsor.fun(Y, 1 - outlier.pct, feature.dat.type)
  # }

  # TODO: clean this up now that we provide both
  # Determine if the model includes random effects
  if (!is.null(random_effects)) {
    random.effect <- TRUE
  } else {
    random.effect <- FALSE
  }

  # What's the point of this?
  #
  # Assign names to taxa and samples
  if (is.null(rownames(feature.dat))) {
    taxa.name <- (1:nrow(feature.dat))[keep.tax]
  } else {
    taxa.name <- rownames(feature.dat)[keep.tax]
  }
  if (is.null(rownames(meta.dat))) {
    samp.name <- (1:nrow(meta.dat))[keep.sam]
  } else {
    samp.name <- rownames(meta.dat)[keep.sam]
  }

  # The original code does zero handling here. We assume user has already done
  # it how they want to do it.
  #
  # There are two methods that it provides. We should include these as zero
  # replacement options too, but in the normal mpd way.
  #
  # Then the code does the CLR transformation. But we also assume the user has
  # done this already.

  # TODO: this is not really how we want to handle warnings and stuff.
  #
  # Fit linear models or linear mixed effects models
  if (!random.effect) {
    fit <- withCallingHandlers(
      stats::lm(stats::as.formula(paste0("W", fixed_effects)), Z),
      message = function(cond) invokeRestart("muffleMessage")
    )
    res <- do.call(rbind, stats::coef(summary(fit)))
    df <- rep(n - ncol(stats::model.matrix(fit)), m)
  } else {
    fun <- function(i) {
      # lme is a bit more fiddly than lmerTest::lmer. We need to be more
      # explicit about the data and the formulas so that nlme::lme can actually
      # find it.
      Z_local <- Z
      Z_local$w <- W[, i]
      warns <- character(0)
      fit <- withCallingHandlers(
        nlme::lme(
          fixed = stats::as.formula(
            paste0("w", fixed_effects),
            env = parent.frame()
          ),
          data = Z_local,
          # TODO: put an assertion that random_effects isn't null. It
          # _shouldn't_ be since we are here, but best to be explicit about it.
          random = stats::as.formula(
            paste0("w", random_effects),
            env = parent.frame()
          )
        ),
        warning = function(cond) {
          warns <<- c(warns, conditionMessage(cond))
          invokeRestart("muffleWarning")
        },
        message = function(cond) invokeRestart("muffleMessage")
      )
      list(
        coefs = fit |>
          summary() |>
          stats::coef() |>
          lme_coef_to_lmerTest_coef(),
        warnings = warns
      )
    }
    res_raw <- lapply(1:m, fun)
    fit_warnings <- lapply(res_raw, `[[`, "warnings")
    res <- do.call(rbind, lapply(res_raw, `[[`, "coefs"))

    # Aggregate and report model diagnostics
    n_singular <- sum(vapply(
      fit_warnings,
      function(w) any(grepl("singular", w, ignore.case = TRUE)),
      logical(1)
    ))
    n_convergence <- sum(vapply(
      fit_warnings,
      function(w) any(grepl("converge", w, ignore.case = TRUE)),
      logical(1)
    ))
    if (n_singular > 0 || n_convergence > 0) {
      message(
        "  Model diagnostics: ",
        n_singular,
        " singular fit(s), ",
        n_convergence,
        " convergence warning(s) out of ",
        m,
        " taxa"
      )
    }
  }

  # Extract and process results
  res.intc <- res[which(rownames(res) == "(Intercept)"), ]
  rownames(res.intc) <- NULL
  baseMean <- 2^res.intc[, 1]
  baseMean <- baseMean / sum(baseMean) * 1e6

  # Function to process output for each variable
  output.fun <- function(x) {
    res.voi <- res[which(rownames(res) == x), ]
    rownames(res.voi) <- NULL

    if (random.effect) {
      df <- res.voi[, 3]
    }

    # Slope estimate in the model
    log2FoldChange <- res.voi[, 1]
    lfcSE <- res.voi[, 2]

    # Estimate and correct for bias using the mode of the regression coefficients
    bias <- tryCatch(
      withCallingHandlers(
        mlv(
          sqrt(n) * log2FoldChange,
          method = "meanshift",
          kernel = "gaussian"
        ) /
          sqrt(n),
        message = function(cond) invokeRestart("muffleMessage")
      ),
      error = function(e) {
        message(
          "  Mode estimation (mlv) failed for variable '",
          x,
          "'; using median for bias correction."
        )
        stats::median(log2FoldChange)
      }
    )
    log2FoldChange <- log2FoldChange - bias
    stat <- log2FoldChange / lfcSE

    # Calculate p-values and adjust for multiple testing
    pvalue <- 2 * stats::pt(-abs(stat), df)
    padj <- stats::p.adjust(pvalue, method = p_adjustment_method)
    output <- cbind.data.frame(
      baseMean,
      log2FoldChange,
      lfcSE,
      stat,
      pvalue,
      padj,
      df
    )
    rownames(output) <- taxa.name
    return(list(bias = bias, output = output))
  }

  # Process results for all variables
  variables <- unique(rownames(res))[-1]
  variables.n <- length(variables)
  bias <- rep(NA, variables.n)
  output <- list()
  for (i in 1:variables.n) {
    tmp <- output.fun(variables[i])
    output[[i]] <- tmp[[2]]
    bias[i] <- tmp[[1]]
  }
  names(output) <- variables

  # Assign row and column names to the final data
  rownames(Y) <- taxa.name
  colnames(Y) <- samp.name
  rownames(Z) <- samp.name

  # Build diagnostics
  fit_diag <- list(
    model.type = if (random.effect) "lmer" else "stats::lm",
    n.taxa = m
  )
  if (random.effect) {
    fit_diag$n.singular <- n_singular
    fit_diag$n.convergence <- n_convergence
    fit_diag$warning.messages <- unique(unlist(fit_warnings))
  }

  # Return the results
  return(list(
    variables = variables,
    bias = bias,
    output = output,
    feature.dat.use = Y,
    meta.dat.use = Z,
    fit.diagnostics = fit_diag
  ))
}
