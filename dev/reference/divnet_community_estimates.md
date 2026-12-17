# Generate community estimates using DivNet

Estimates the true composition of each sample with DivNet (Willis and
Martin 2022), and draws parametric bootstrap replicates of those
estimates. DivNet models the ALR-transformed counts as multivariate
normal, with a mean that depends on the sample covariates, and fits the
model with a Monte Carlo Expectation-Maximization algorithm. Samples
with the same covariate values share information, so they receive the
same estimated composition.

The estimates and replicates are inputs to diversity functions such as
[`shannon()`](https://micropraxis.github.io/micropraxis/dev/reference/shannon.md)
and
[`aitchison_distance()`](https://micropraxis.github.io/micropraxis/dev/reference/aitchison_distance.md),
which use the replicates to estimate variances.

## Usage

``` r
divnet_community_estimates(
  x,
  covariates,
  base_feature_index,
  expectation_maximization_iterations,
  monte_carlo_iterations,
  step_size,
  zero_replacement_value,
  bootstrap_count
)

# Default S3 method
divnet_community_estimates(
  x,
  covariates,
  base_feature_index,
  expectation_maximization_iterations,
  monte_carlo_iterations,
  step_size,
  zero_replacement_value,
  bootstrap_count
)

# S3 method for class 'micropraxis_dataset'
divnet_community_estimates(
  x,
  covariates,
  base_feature_index,
  expectation_maximization_iterations,
  monte_carlo_iterations,
  step_size,
  zero_replacement_value,
  bootstrap_count
)
```

## Arguments

- x:

  A micropraxis dataset of counts with at least two samples.

- covariates:

  A one-sided formula specifying the sample covariates, such as
  `~ BodySite`. Variables are taken from the sample data of `x`.

- base_feature_index:

  The index of the feature to use as the base for the ALR
  transformation, a whole number between 1 and the number of features.
  See the "Choosing the base feature" section.

- expectation_maximization_iterations:

  The number of Expectation-Maximization iterations to perform. The
  first half are discarded as burn-in. Must be an even whole number of
  at least 2. The original DivNet uses 6 in its "fast" preset and 10 in
  its "careful" preset.

- monte_carlo_iterations:

  The number of Monte Carlo (Metropolis-Hastings) iterations to perform
  within each Expectation-Maximization iteration. The first half are
  discarded as burn-in. Must be an even whole number of at least 2. The
  original DivNet uses 500 in its "fast" preset and 1000 in its
  "careful" preset.

- step_size:

  The variance of the Metropolis-Hastings proposals in the Monte Carlo
  iterations, a single positive finite number. The original DivNet uses
  0.01 in both its "fast" and "careful" presets.

- zero_replacement_value:

  The value that replaces each zero count before the ALR transformation,
  a single positive finite number. Nonzero counts are left unchanged.
  The original DivNet calls this the perturbation and uses 0.05 by
  default.

- bootstrap_count:

  The number of parametric bootstrap replicates to perform, a whole
  number of at least 2. The original DivNet uses 5 by default.

## Value

An object of class
`c("micropraxis_divnet_community_estimates", "micropraxis_community_estimates", "micropraxis")`
(see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)),
a list with these fields:

- `community_estimate`:

  A numeric matrix of the estimated composition of each sample, with one
  row per sample and one column per feature. Row names are the sample
  IDs and column names the feature IDs. Each row holds proportions until
  the estimates are transformed, for example with
  [`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md).

- `replicates`:

  A list with one matrix per bootstrap replicate, each with the same
  shape, dimnames, and data type as `community_estimate`.

- `sample_data`:

  The sample data of `x`, a data frame with one row per sample.

The sample and feature IDs and provenance are available with
[`sample_ids()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_ids.md),
[`feature_ids()`](https://micropraxis.github.io/micropraxis/dev/reference/feature_ids.md),
and
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md).

## Choosing the tuning settings

The original DivNet R package offers two tuning presets, "fast" (its
default) and "careful". In terms of this function's arguments they are:

|                                       |        |           |
|---------------------------------------|--------|-----------|
| Argument                              | "fast" | "careful" |
| `expectation_maximization_iterations` | 6      | 10        |
| `monte_carlo_iterations`              | 500    | 1000      |
| `step_size`                           | 0.01   | 0.01      |

Both presets discard the first half of each set of iterations as
burn-in, as this function always does. Outside the presets, the original
DivNet defaults to a `zero_replacement_value` of 0.05 and a
`bootstrap_count` of 5.

More iterations give a more stable fit at the cost of run time, which
grows roughly in proportion to the product of the two iteration counts
and to `bootstrap_count` plus one, since every bootstrap replicate
refits the model. This implementation is fast enough that the "careful"
settings are usually practical.

## Choosing the base feature

When no base is given, the original DivNet picks the most abundant
feature, by total count, among the features observed in every sample,
and fails if no feature is observed in every sample. That is a good
default choice here as well. When no feature is observed in every
sample, the original DivNet documentation recommends trying several
highly abundant features as the base to confirm that the results are
robust to the choice.

## Differences from the original DivNet

- Only DivNet's diagonal network is implemented, which uses only the
  diagonal of the estimated covariance matrix in the Monte Carlo
  iterations. This corresponds to `network = "diagonal"` in the original
  DivNet, whose default is instead a generalized inverse of the full
  covariance matrix.

- Variances come only from the parametric bootstrap. The original DivNet
  also offers a nonparametric bootstrap.

- `covariates` and `base_feature_index` must be given. The original
  DivNet defaults to treating each sample as its own group and to
  picking the base feature as described above.

## Validation

DivNet's diversity estimates and their bootstrap variances are described
and evaluated in Willis and Martin (2022). The model fit and parametric
bootstrap behind this function are tested against the original DivNet
implementation, with `network = "diagonal"` and the "fast" preset, on a
reference dataset.

## References

Willis, Amy D., and Bryan D. Martin. 2022. “Estimating Diversity in
Networked Ecological Communities.” Biostatistics (Oxford, England) 23
(1): 207–22.
