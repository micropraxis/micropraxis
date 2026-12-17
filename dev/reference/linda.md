# Linear (Lin) model for differential abundance (DA) analysis

Linear (Lin) model for differential abundance (DA) analysis

## Usage

``` r
linda(x, fixed_effects, random_effects, p_adjustment_method)

# Default S3 method
linda(x, fixed_effects, random_effects, p_adjustment_method)

# S3 method for class 'micropraxis_dataset'
linda(x, fixed_effects, random_effects, p_adjustment_method)
```

## Arguments

- x:

  A micropraxis dataset

- fixed_effects:

  A one-sided formula specifying the fixed effects of the model, such as
  `~ Day + Dose`.

- random_effects:

  A one-sided formula specifying any random effects of the model, such
  as `~ 1 | SubjectID`. Pass `NULL` if the model has no random effects.

- p_adjustment_method:

  The method used to adjust p-values for multiple testing, one of
  [stats::p.adjust.methods](https://rdrr.io/r/stats/p.adjust.html). It
  is passed to
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html), whose
  documentation describes each method. The original LinDA implementation
  uses `"BH"` (Benjamini-Hochberg) by default.

## Value

A `micropraxis_linda` object (see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)),
a list with these fields:

- `compositional_bias`:

  A numeric vector of the estimated compositional bias for each model
  term other than the intercept, in log2 units. It is named by term,
  such as `"doseLow"` for level `Low` of a `dose` factor. CLR values are
  relative to each sample's geometric mean, which shifts every feature's
  estimate for a term by a common amount. LinDA estimates that shift as
  the mode of the term's estimates across features and has subtracted it
  from `log_fold_change`.

- `compositional_bias_estimator`:

  A character vector, named by term like `compositional_bias`, saying
  how each term's bias was estimated: `"mode"`, or `"median"` when the
  mode could not be estimated. As in the original LinDA implementation,
  the median is used as a fallback, and a message names the term when it
  is.

- `differential_abundance`:

  A list of data frames, one per model term other than the intercept,
  named by term. Each has one row per feature, with the feature IDs as
  row names, and the numeric columns `base_mean`, `log_fold_change`,
  `log_fold_change_standard_error`, `statistic`, `p_value`,
  `adjusted_p_value`, and `degrees_of_freedom`. Fold changes and their
  standard errors are in log2 units.

The provenance is available with
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md).

## Details

LinDA accepts CLR data transformed using any valid logarithm base. The
input is converted to base 2 before fitting, so results do not depend on
the base used by
[`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md).
`log_fold_change`, `log_fold_change_standard_error`, and the
`compositional_bias` estimates are in log2 units.

As in the original LinDA implementation, numeric variables used in
`fixed_effects` or `random_effects` are centered and scaled to unit
standard deviation (with [`scale()`](https://rdrr.io/r/base/scale.html))
before fitting. Factor, character, and logical variables are not
changed. For a numeric variable, `log_fold_change`, its standard error,
and the `compositional_bias` are therefore per standard deviation of
that variable across the samples in `x`, not per unit. For example, with
`fixed_effects = ~ Day`, divide `log_fold_change` by
`sd(x$sample_data$Day)` to get the change in log2 abundance per day. The
scaling does not change `statistic`, `p_value`, or `adjusted_p_value`.

With `random_effects`, a linear mixed-effects model is fit to each
feature with [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html). If
any feature's model cannot be fit, for example because it fails to
converge, `linda()` stops with a `micropraxis_data_error` (see
[micropraxis_conditions](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md))
naming that feature. Warnings from the fits are passed on unchanged.

## Validation

LinDA's false discovery rate control is shown in Zhou et al. (2022).
This implementation is tested against the original LinDA implementation
on a reference dataset with a mixed-effects model. Bias estimates, base
means, log fold changes, their standard errors, and test statistics
agree to the relative tolerances specified in the tests. Mixed-effects
models are fit with nlme rather than with lme4 and lmerTest, so degrees
of freedom are estimated differently. This accounts for the differences
in p-values.

## References

Zhou, Huijuan, Kejun He, Jun Chen, and Xianyang Zhang. 2022. “LinDA:
Linear Models for Differential Abundance Analysis of Microbiome
Compositional Data.” Genome Biology 23 (1): 95.
