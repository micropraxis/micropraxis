# PERMANOVA: Permutational Multivariate Analysis of Variance

PERMANOVA: Permutational Multivariate Analysis of Variance

## Usage

``` r
permanova(x, grouping_variable, permutation_count)

# Default S3 method
permanova(x, grouping_variable, permutation_count)

# S3 method for class 'micropraxis_dataset'
permanova(x, grouping_variable, permutation_count)
```

## Arguments

- x:

  An object

- grouping_variable:

  The name of the sample data column whose levels define the groups. It
  must have no `NA` values (remove or impute them first), at least two
  levels, and at least one level with more than one sample.

- permutation_count:

  The number of permutations to use, a whole number of at least 1.

## Value

A `micropraxis_permanova` object (see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)),
a list with these fields:

- `f_value`:

  The pseudo-F statistic of the observed grouping, a single number.

- `f_value_null_distribution`:

  A numeric vector of the pseudo-F statistics with the grouping
  permuted, one per permutation.

- `p_value`:

  The permutation p-value, a single number: the share of the observed
  and permuted statistics that are at least `f_value`,
  `(sum(f_value_null_distribution >= f_value) + 1) / (permutation_count + 1)`.

The provenance is available with
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md).

## Validation

PERMANOVA and its permutation p-value are described in Anderson (2001).
This implementation follows scikit-bio's (Aton et al. 2026).

## References

Anderson, Marti J. 2001. “A New Method for Non-parametric Multivariate
Analysis of Variance: NON-PARAMETRIC MANOVA FOR ECOLOGY.” Austral
Ecology 26 (1): 32–46.

Aton, Matthew, Daniel McDonald, Jorge Cañardo Alastuey, et al. 2026.
“Scikit-Bio: A Fundamental Python Library for Biological Omic Data
Analysis.” Nature Methods 23 (2): 274–76.
