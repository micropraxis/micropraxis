# Bayesian-multiplicative zero replacement

Replaces count zeros with the geometric Bayesian-multiplicative (GBM)
method of zCompositions::cmultRepl. It picks the Dirichlet prior
hyper-parameters using the geometric mean for `s` and a leave-one-out
estimate for `t`.

## Usage

``` r
replace_zeros_bayesian_multiplicative(x)

# Default S3 method
replace_zeros_bayesian_multiplicative(x)

# S3 method for class 'micropraxis_dataset'
replace_zeros_bayesian_multiplicative(x)
```

## Arguments

- x:

  A micropraxis dataset of untransformed counts that contains at least
  one zero. Every feature must have positive counts in at least two
  samples; see Details.

## Value

The input dataset with zeros replaced in `counts` and a
`"replace_zeros_bayesian_multiplicative"` step added to its provenance.

## Details

The prior for each sample is estimated from the counts of the other
samples (the leave-one-out estimate of `t`). A feature with positive
counts in only one sample has no counts in the other samples, so its
prior is zero for that sample and the method is undefined. An error
naming such features is raised before any replacement; remove them
first, for example with
[`filter_features()`](https://micropraxis.github.io/micropraxis/dev/reference/filter_features.md).

As in zCompositions, an imputed value that would make a zero look more
abundant than the smallest observed proportion of its feature is lowered
to 65% of that smallest proportion.

## References

Martín-Fernández, Josep-Antoni, Karel Hron, Matthias Templ, Peter
Filzmoser, and Javier Palarea-Albaladejo. 2015. "Bayesian-Multiplicative
Treatment of Count Zeros in Compositional Data Sets." Statistical
Modelling 15 (2): 134–58.

Palarea-Albaladejo, Javier, and Josep Antoni Martín-Fernández. 2015.
"zCompositions — R Package for Multivariate Imputation of Left-Censored
Data under a Compositional Approach." Chemometrics and Intelligent
Laboratory Systems 143 (April): 85–96.
