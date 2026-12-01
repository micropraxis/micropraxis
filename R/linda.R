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
# Last upstream update based on: 11fb6e01f271c11bd8f6f1a97ad5a13908ab19a0
#                                (2026-06-06)
#
# The main changes include getting it to work with micropraxis datasets,
# vendoring modeest functionality, switching from lmerTest to nlme package to reduce
# dependencies, and removing the parallel option, removing a bunch of the
# pre-processing stuff (as they become explicit steps in our pkg), and
# rescaling CLR input to base 2 before fitting.

# Internal `linda` object constructor. Does no validation.
new_linda <- function(
  compositional_bias,
  compositional_bias_estimator,
  differential_abundance,
  provenance
) {
  new_micropraxis_object(
    list(
      compositional_bias = compositional_bias,
      compositional_bias_estimator = compositional_bias_estimator,
      differential_abundance = differential_abundance
    ),
    class = "micropraxis_linda",
    attributes = list(micropraxis_provenance = provenance)
  )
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
  if (!isTRUE(all.equal(colnames(lme_coef), expected_colnames))) {
    stop_internal(
      "lme coefficients didn't have the expected colnames",
      call = quote(linda())
    )
  }

  new_colnames <- c("Estimate", "Std. Error", "df", "t value", "Pr(>|t|)")

  colnames(lme_coef) <- new_colnames

  lme_coef
}

# LinDA supplies its own response, so effects must be one-sided formulas.
validate_linda_effects_formula <- function(formula, argument, call) {
  if (!inherits(formula, "formula") || length(formula) != 2) {
    stop_assertion(
      paste0(
        "`",
        argument,
        "` must be a one-sided formula, such as `~ Day + Dose`."
      ),
      call = call
    )
  }

  invisible(formula)
}

# Add LinDA's internal response without converting the user's parsed expression
# to character and back. Retaining the environment allows formula-local helper
# functions to remain available during model evaluation.
formula_with_response <- function(formula, response) {
  stats::as.formula(
    call("~", as.name(response), formula[[2]]),
    env = environment(formula)
  )
}

# Get all the variable names from the fixed- and random-effects formulas. Only
# fixed effects are required. Pass NULL for random effects if there are none.
all_variables <- function(fixed_effects, random_effects) {
  if (is.null(random_effects)) {
    all.vars(fixed_effects)
  } else {
    c(all.vars(fixed_effects), all.vars(random_effects))
  }
}

check_all_variables <- function(allvars, sample_data_names, call) {
  missing_vars <- setdiff(allvars, sample_data_names)
  if (length(missing_vars) > 0) {
    stop_assertion(
      paste0(
        "The following variables are not present in the sample data: ",
        paste(missing_vars, collapse = ", ")
      ),
      call = call
    )
  }
}

# coef(summary(fit)) returns a list of per-taxon coefficient matrices when fit
# is a multivariate lm (i.e. more than one taxon fit at once), but a single
# plain matrix when there is only one taxon (m == 1), since lm() then treats
# the response as univariate. do.call(rbind, .) errors on the latter case, so
# branch on whether we actually have a list to rbind.
#
# (This is one of the patches to linda since we vendored it.)
bind_lm_summary_coefs <- function(fit) {
  coef_summary <- stats::coef(summary(fit))
  if (is.list(coef_summary)) {
    do.call(rbind, coef_summary)
  } else {
    coef_summary
  }
}

#' Linear (Lin) model for differential abundance (DA) analysis
#'
#' @param x A micropraxis dataset
#'
#' @param fixed_effects A one-sided formula specifying the fixed effects of the
#'   model, such as `~ Day + Dose`.
#'
#' @param random_effects A one-sided formula specifying any random effects of
#'   the model, such as `~ 1 | SubjectID`. Pass `NULL` if the model has no random
#'   effects.
#'
#' @param p_adjustment_method The method used to adjust p-values for multiple
#'   testing, one of [stats::p.adjust.methods]. It is passed to
#'   [stats::p.adjust()], whose documentation describes each method. The
#'   original LinDA implementation uses `"BH"` (Benjamini-Hochberg) by default.
#'
#' @details LinDA accepts CLR data transformed using any valid logarithm base.
#' The input is converted to base 2 before fitting, so results do not depend on
#' the base used by [clr()]. `log_fold_change`,
#' `log_fold_change_standard_error`, and the `compositional_bias` estimates are
#' in log2 units.
#'
#' As in the original LinDA implementation, numeric variables used in
#' `fixed_effects` or `random_effects` are centered and scaled to unit standard
#' deviation (with [scale()]) before fitting. Factor, character, and logical
#' variables are not changed. For a numeric variable, `log_fold_change`, its
#' standard error, and the `compositional_bias` are therefore per standard
#' deviation of that variable across the samples in `x`, not per unit. For
#' example, with `fixed_effects = ~ Day`, divide `log_fold_change` by
#' `sd(x$sample_data$Day)` to get the change in log2 abundance per day. The
#' scaling does not change `statistic`, `p_value`, or `adjusted_p_value`.
#'
#' With `random_effects`, a linear mixed-effects model is fit to each feature
#' with [nlme::lme()]. If any feature's model cannot be fit, for example because
#' it fails to converge, `linda()` stops with a `micropraxis_data_error` (see
#' [micropraxis_conditions]) naming that feature.
#' Warnings from the fits are passed on unchanged.
#'
#' @return A `micropraxis_linda` object (see [micropraxis_classes]), a list
#'   with these fields:
#'   \describe{
#'     \item{`compositional_bias`}{A numeric vector of the estimated
#'       compositional bias for each model term other than the intercept, in
#'       log2 units. It is named by term, such as `"doseLow"` for level `Low`
#'       of a `dose` factor. CLR values are relative to each sample's geometric
#'       mean, which shifts every feature's estimate for a term by a common
#'       amount. LinDA estimates that shift as the mode of the term's estimates
#'       across features and has subtracted it from `log_fold_change`.}
#'     \item{`compositional_bias_estimator`}{A character vector, named by term
#'       like `compositional_bias`, saying how each term's bias was estimated:
#'       `"mode"`, or `"median"` when the mode could not be estimated. As in
#'       the original LinDA implementation, the median is used as a fallback,
#'       and a message names the term when it is.}
#'     \item{`differential_abundance`}{A list of data frames, one per model
#'       term other than the intercept, named by term. Each has one row per
#'       feature, with the feature IDs as row names, and the numeric columns
#'       `base_mean`, `log_fold_change`, `log_fold_change_standard_error`,
#'       `statistic`, `p_value`, `adjusted_p_value`, and `degrees_of_freedom`.
#'       Fold changes and their standard errors are in log2 units.}
#'   }
#'   The provenance is available with [provenance()].
#'
#' @section Validation: LinDA's false discovery rate control is shown in Zhou et
#' al. (2022). This implementation is tested against the original LinDA
#' implementation on a reference dataset with a mixed-effects model. Bias
#' estimates, base means, log fold changes, their standard errors, and test
#' statistics agree to the relative tolerances specified in the tests.
#' Mixed-effects models are fit with nlme rather than with lme4 and lmerTest, so
#' degrees of freedom are estimated differently. This accounts for the
#' differences in p-values.
#'
#' @references Zhou, Huijuan, Kejun He, Jun Chen, and Xianyang Zhang. 2022.
#' “LinDA: Linear Models for Differential Abundance Analysis of Microbiome
#' Compositional Data.” Genome Biology 23 (1): 95.
#'
#' @export
#'
linda <- function(
  x,
  fixed_effects,
  random_effects,
  p_adjustment_method
) {
  UseMethod("linda")
}

#' @rdname linda
#' @export
linda.default <- function(
  x,
  fixed_effects,
  random_effects,
  p_adjustment_method
) {
  stop_dispatch(
    generic = "linda",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}


#' @rdname linda
#' @export
linda.micropraxis_dataset <- function(
  x,
  fixed_effects,
  random_effects,
  p_adjustment_method
) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)

  assert_data_type(x, allowed = "clr", call = user_call)

  validate_linda_effects_formula(
    formula = fixed_effects,
    argument = "fixed_effects",
    call = user_call
  )
  if (!is.null(random_effects)) {
    validate_linda_effects_formula(
      formula = random_effects,
      argument = "random_effects",
      call = user_call
    )
  }

  # p.adjust() resolves `method` with match.arg(), which accepts prefixes such
  # as "bonf". Validate the exact name here so prefixes are rejected.
  p_adjustment_method <- match_choice(
    p_adjustment_method,
    choices = stats::p.adjust.methods,
    argument_name = "p_adjustment_method",
    call = user_call
  )

  # Here are a bunch of to dos that the original code does. Many of these will
  # be handled in earier steps in this package, but I'm putting them all down
  # here so that we can ensure we have something implemented to take care of
  # them all.
  #
  # TODO: remove samples with NA values in any of the variables of the formula (we throw in this function)
  # TODO: remove samples with zero total (handle this in filtering functions)
  # TODO: Filter features based on prevalence, mean abundance, and maximum abundance (handle in filtering functions)
  # TODO: early return if all features were filtered out (handle in filtering functions)
  # TODO: Warn about features with less than 3 nonzero values (handle in filtering functions and on dataset creation)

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
    sample_data_names = colnames(meta.dat),
    call = user_call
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
    stop_assertion(msg, call = user_call)
  }

  # TODO: this Z data frame will have weird colnames. Not sure if it's important to fix or not.
  #
  # drop = FALSE guards against single-variable formulas (allvars of length 1)
  # collapsing meta.dat[, allvars] to a vector instead of a data frame.
  Z <- as.data.frame(meta.dat[, allvars, drop = FALSE])

  # TODO: linda should not be doing its own sample filtering, if there are NA
  # values here, it should stop and the user should deal with them.
  #
  # Filter samples: remove samples with NA values in any of the variables
  keep.sam <- which(rowSums(is.na(Z)) == 0)
  # drop = FALSE guards against a single surviving sample collapsing Y/Z to
  # vectors, which would break downstream matrix operations (t(Y), ncol(Y),
  # etc.).
  Y <- feature.dat[, keep.sam, drop = FALSE]
  Z <- as.data.frame(Z[keep.sam, , drop = FALSE])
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

  # CLR values may be in any base. LinDA's published model, and our baseMean
  # back-transform below, are in base 2, so convert once up front.
  base <- log_base(x)
  if (is.null(base)) {
    stop_internal("CLR data has no recorded log base", call = user_call)
  }
  W <- W * (log(base) / log(2))

  # Scale numerical variables in the sample_data
  ind <- sapply(seq_len(ncol(Z)), function(i) is.numeric(Z[, i]))
  Z[, ind] <- scale(Z[, ind])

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
    taxa.name <- seq_len(nrow(feature.dat))[keep.tax]
  } else {
    taxa.name <- rownames(feature.dat)[keep.tax]
  }
  if (is.null(rownames(meta.dat))) {
    samp.name <- seq_len(nrow(meta.dat))[keep.sam]
  } else {
    samp.name <- rownames(meta.dat)[keep.sam]
  }

  # The original code does zero handling here. We assume user has already done
  # it how they want to do it.
  #
  # There are two methods that it provides. We should include these as zero
  # replacement options too, but in the normal dataset way.
  #
  # Then the code does the CLR transformation. But we also assume the user has
  # done this already.

  # TODO: this is not really how we want to handle warnings and stuff.
  #
  # Fit linear models or linear mixed effects models
  if (!random.effect) {
    fixed_formula <- formula_with_response(fixed_effects, response = "W")
    model_data <- c(list(W = W), as.list(Z))
    fit <- withCallingHandlers(
      stats::lm(fixed_formula, data = model_data),
      message = function(cond) invokeRestart("muffleMessage")
    )
    res <- bind_lm_summary_coefs(fit)
    df <- rep(n - ncol(stats::model.matrix(fit)), m)
  } else {
    fun <- function(i) {
      # lme is a bit more fiddly than lmerTest::lmer. We need to be more
      # explicit about the data and the formulas so that nlme::lme can actually
      # find it.
      Z_local <- Z
      Z_local$w <- W[, i]
      # Warnings from nlme::lme() are not captured: they reach the user as
      # ordinary warnings rather than being summarized into a field.
      #
      # nlme::lme() reports a failed fit, such as a convergence failure, as an
      # error. Every feature needs a fit for the bias estimate, so one failure
      # stops linda(). The error is re-raised to name the feature, which nlme's
      # message cannot.
      fit <- tryCatch(
        withCallingHandlers(
          nlme::lme(
            fixed = formula_with_response(fixed_effects, response = "w"),
            data = Z_local,
            random = random_effects
          ),
          message = function(cond) invokeRestart("muffleMessage")
        ),
        error = function(cond) {
          stop_data(
            paste0(
              "The mixed-effects model could not be fit for feature '",
              taxa.name[i],
              "': ",
              conditionMessage(cond),
              "\nConsider removing the feature or simplifying ",
              "`random_effects`."
            ),
            call = user_call
          )
        }
      )
      fit |>
        summary() |>
        stats::coef() |>
        lme_coef_to_lmerTest_coef()
    }
    res <- do.call(rbind, lapply(seq_len(m), fun))
  }

  # Extract and process results
  # drop = FALSE guards against a single taxon (m == 1) collapsing res.intc
  # to a vector, which would break the res.intc[, 1] indexing below.
  res.intc <- res[which(rownames(res) == "(Intercept)"), , drop = FALSE]
  rownames(res.intc) <- NULL
  baseMean <- 2^res.intc[, 1]
  baseMean <- baseMean / sum(baseMean) * 1e6

  # Function to process output for each variable
  output.fun <- function(x) {
    # drop = FALSE guards against a single taxon (m == 1) collapsing res.voi
    # to a vector, which would break the column indexing below.
    res.voi <- res[which(rownames(res) == x), , drop = FALSE]
    rownames(res.voi) <- NULL

    if (random.effect) {
      df <- res.voi[, 3]
    }

    # Slope estimate in the model
    logFoldChange <- res.voi[, 1]
    lfcSE <- res.voi[, 2]

    # Estimate and correct for bias using the mode of the regression coefficients
    #
    # The median fallback is upstream LinDA's. It changes every result for the
    # term, so which estimator ran is recorded in the result, not only in the
    # message.
    bias_estimator <- "mode"
    bias <- tryCatch(
      withCallingHandlers(
        mlv(
          sqrt(n) * logFoldChange,
          method = "meanshift",
          kernel = "gaussian"
        ) /
          sqrt(n),
        message = function(cond) invokeRestart("muffleMessage")
      ),
      error = function(e) {
        message_micropraxis(
          paste0(
            "The mode of the log fold changes could not be estimated for ",
            "term '",
            x,
            "' (",
            conditionMessage(e),
            "), so the median was used for its compositional bias instead."
          ),
          call = user_call
        )
        bias_estimator <<- "median"
        stats::median(logFoldChange)
      }
    )
    logFoldChange <- logFoldChange - bias
    stat <- logFoldChange / lfcSE

    # Calculate p-values and adjust for multiple testing
    pvalue <- 2 * stats::pt(-abs(stat), df)
    padj <- stats::p.adjust(pvalue, method = p_adjustment_method)
    output <- cbind.data.frame(
      base_mean = baseMean,
      log_fold_change = logFoldChange,
      log_fold_change_standard_error = lfcSE,
      statistic = stat,
      p_value = pvalue,
      adjusted_p_value = padj,
      degrees_of_freedom = df
    )
    rownames(output) <- taxa.name
    return(list(bias = bias, bias_estimator = bias_estimator, output = output))
  }

  # Process results for all variables
  variables <- unique(rownames(res))[-1]
  variables.n <- length(variables)
  bias <- rep(NA, variables.n)
  names(bias) <- variables
  bias_estimator <- rep(NA_character_, variables.n)
  names(bias_estimator) <- variables
  output <- list()
  for (i in seq_len(variables.n)) {
    tmp <- output.fun(variables[i])
    output[[i]] <- tmp$output
    bias[i] <- tmp$bias
    bias_estimator[i] <- tmp$bias_estimator
  }
  names(output) <- variables

  # Assign row and column names to the final data
  rownames(Y) <- taxa.name
  colnames(Y) <- samp.name
  rownames(Z) <- samp.name

  new_linda(
    compositional_bias = bias,
    compositional_bias_estimator = bias_estimator,
    differential_abundance = output,
    provenance = provenance(x) |>
      append_step(
        step = "linda",
        arguments = list(
          fixed_effects = fixed_effects,
          random_effects = random_effects,
          p_adjustment_method = p_adjustment_method
        ),
        call = match.call()
      )
  )
}

#' Convert a linda object to a data frame
#'
#' @param x A `micropraxis_linda` object.
#' @param row.names Provide row names for the output data frame.
#' @param ... Any additional arguments to this function are ignored.
#'
#' @return A data frame with one row per feature and model term: a
#'   `feature_id` column, a `term` column, then the columns of the tables in
#'   the `differential_abundance` field of `x` (see [linda()]).
#'
#' @export
#'
as.data.frame.micropraxis_linda <- function(x, row.names = NULL, ...) {
  user_call <- sys.call(-1L)

  check_object_version(x, call = user_call)
  terms <- names(x$differential_abundance)

  col.names <- colnames(x$differential_abundance[[1]])

  tables <- lapply(terms, function(term) {
    dat <- x$differential_abundance[[term]]

    dat$feature_id <- rownames(dat)

    dat$term <- term
    dat
  })

  result <- do.call(rbind, tables)
  rownames(result) <- row.names

  # We control the colnames of the output, so this should never trigger
  if (any(c("feature_id", "term") %in% col.names)) {
    stop_internal(
      "feature_id and term are already column names in the output",
      call = user_call
    )
  }

  # Reorder so the feature_id and term are on the left
  result[, c("feature_id", "term", col.names)]
}
