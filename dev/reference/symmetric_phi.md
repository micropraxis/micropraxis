# Symmetric phi proportionality

Measures how proportional each pair of features is across samples, with
the symmetric phi (phi_s) statistic, and estimates a false discovery
rate for a range of cutoffs by permutation. For the CLR values `x` and
`y` of two features:

## Usage

``` r
symmetric_phi(x, cutoffs, permutation_count, target_false_discovery_rate)

# Default S3 method
symmetric_phi(x, cutoffs, permutation_count, target_false_discovery_rate)

# S3 method for class 'micropraxis_dataset'
symmetric_phi(x, cutoffs, permutation_count, target_false_discovery_rate)
```

## Arguments

- x:

  A CLR-transformed dataset, as made by
  [`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md).

- cutoffs:

  A numeric vector of finite cutoff values in strictly increasing order
  for FDR testing, e.g. `seq(from = 0.01, to = 1, by = 0.01)`. Repeated
  or out-of-order values are rejected. A single cutoff is allowed, but
  it is both the first and the last cutoff, so the chosen `cutoff`
  always comes with a warning (see the return value). Names, if any, are
  ignored.

- permutation_count:

  The number of permutations for FDR testing (e.g., 100). Must be a
  whole number of at least 1.

- target_false_discovery_rate:

  The target false discovery rate (e.g., 0.05). Must be a single number
  greater than 0 and at most 1.

## Value

A `micropraxis_proportionality` object (see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)),
a list with these fields:

- `values`:

  A numeric matrix of the phi_s value of each pair of features, with one
  row and one column per feature and the feature IDs as row and column
  names.

- `false_discovery_rates`:

  A data frame with one row per cutoff, in the order of `cutoffs`, and
  the numeric columns `cutoff` (the cutoff value) and
  `false_discovery_rate` (its estimated false discovery rate). The
  estimate is the expected number of false discoveries, from
  permutations of the data, divided by the number of discoveries. It is
  capped at 1, since permuted data can give more discoveries than the
  real data.

- `cutoff`:

  The cutoff just before the first one whose false discovery rate is at
  least `target_false_discovery_rate`, a single number taken from
  `cutoffs`. When no cutoff reaches the target, it is the largest
  cutoff, with a warning that larger cutoffs might also stay below the
  target. When the first cutoff already reaches the target, it is
  `NA_real_`, with a warning that smaller cutoffs might not.

- `method`:

  The name of the proportionality measure, `"symmetric_phi"`.

The provenance is available with
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md).

## Details

`phi_s = var(x - y) / var(x + y)`

It is 0 when the two features are perfectly proportional, and smaller
values mean more proportional. Unlike phi, it gives the same value
whichever feature of the pair comes first.

At least two samples and two features are required.

Degenerate pairs, including constant or exactly/near anti-correlated
features, are returned as `Inf` and are never counted as discoveries.

A pair counts as a discovery at a cutoff when its phi_s value is
strictly less than the cutoff, so the discoveries at the chosen `cutoff`
are the pairs with `values < cutoff`.

The chosen `cutoff` is conservative, that is, it and every cutoff before
it have a false discovery rate below `target_false_discovery_rate`, even
if some later cutoff dips back below the target. A false discovery rate
equal to the target counts as reaching it.

The false discovery rate at each cutoff is estimated from
`permutation_count` permutations. Each permutation shuffles every
sample's CLR values across its features, which breaks any
proportionality between features, and counts the pairs with phi_s below
the cutoff. The mean count over the permutations, divided by the number
of discoveries in the real data, is the estimate. Permutations use R's
random number generator, so set a seed with
[`set.seed()`](https://rdrr.io/r/base/Random.html) for reproducible
false discovery rates.

## Validation

Lovell et al. (2015) introduce proportionality as an alternative to
correlation for relative data. Quinn et al. (2017) describe phi_s and
the permutation estimate of the false discovery rate, as implemented in
the propr package. This function follows that implementation: its phi_s
values match propr's `"phs"` metric, and its permutations match propr's
`permutation_option = "sample-wise"`. Unlike propr, it caps the false
discovery rate at 1 and chooses a cutoff from the target false discovery
rate. The false discovery rates therefore rest on the propr
implementation.

## References

Lovell, David, Vera Pawlowsky-Glahn, Juan José Egozcue, Samuel
Marguerat, and Jürg Bähler. 2015. “Proportionality: A Valid Alternative
to Correlation for Relative Data.” PLoS Computational Biology 11 (3):
e1004075.

Quinn, Thomas P., Mark F. Richardson, David Lovell, and Tamsyn M.
Crowley. 2017. “Propr: An R-Package for Identifying Proportionally
Abundant Features Using Compositional Data Analysis.” Scientific Reports
7 (1): 16252.
