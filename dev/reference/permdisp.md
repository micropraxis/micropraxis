# PERMDISP: Test for Homogeneity of Multivariate Groups Dispersions

PERMDISP: Test for Homogeneity of Multivariate Groups Dispersions

## Usage

``` r
permdisp(
  x,
  grouping_variable,
  permutation_count,
  ordination_maximum_dimensions
)

# Default S3 method
permdisp(
  x,
  grouping_variable,
  permutation_count,
  ordination_maximum_dimensions
)

# S3 method for class 'micropraxis_dataset'
permdisp(
  x,
  grouping_variable,
  permutation_count,
  ordination_maximum_dimensions
)
```

## Arguments

- x:

  An object

- grouping_variable:

  The name of the sample data column whose levels define the groups. It
  must have no `NA` values (remove or impute them first), and needs at
  least two levels, each with at least three samples.

- permutation_count:

  The number of permutations to use, a whole number of at least 1.

- ordination_maximum_dimensions:

  The maximum number of principal coordinate axes to keep in the
  ordination, a whole number of at least 1. Values above the number of
  samples minus one are reduced to that. Axes the data do not span,
  whose eigenvalues are zero, are dropped, so the ordination can have
  fewer axes than this. For CLR data, that happens when it exceeds the
  number of features minus one. Dropping them does not change the
  result.

## Value

A `micropraxis_permdisp` object (see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)),
a list with these fields:

- `sample_scores`:

  A numeric matrix of the principal coordinates of the samples, with one
  row per sample and one column per kept axis. Row names are the sample
  IDs and column names `pc1`, `pc2`, and so on.

- `centroids`:

  A numeric matrix of the centroid of each group in the ordination, with
  one row per level of `grouping_variable`, named by level, and the same
  columns as `sample_scores`.

- `group_distances`:

  A data frame with one row per sample and the columns `group`
  (character, the sample's level of `grouping_variable`) and `distance`
  (numeric, the sample's distance to its group's centroid). Row names
  are the sample IDs, in the same order as the rows of `sample_scores`.

- `f_value`:

  The F statistic comparing the groups' distances to their centroids, a
  single number.

- `f_value_null_distribution`:

  A numeric vector of the F statistics with the grouping permuted, one
  per permutation.

- `p_value`:

  The permutation p-value, a single number: the share of the observed
  and permuted statistics that are at least `f_value`,
  `(sum(f_value_null_distribution >= f_value) + 1) / (permutation_count + 1)`.

The provenance is available with
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md).

## Validation

The distance-based test for homogeneity of multivariate dispersions is
described and evaluated by simulation in Anderson (2006). This
implementation follows scikit-bio's (Aton et al. 2026), with two
differences in defaults. It measures dispersion around group centroids,
which matches scikit-bio's `test = "centroid"`; scikit-bio defaults to
the spatial median (`test = "median"`). And scikit-bio keeps 10
ordination axes by default (`dimensions = 10`), while
`ordination_maximum_dimensions` has no default.

## References

Anderson, Marti J. 2006. “Distance-Based Tests for Homogeneity of
Multivariate Dispersions.” Biometrics 62 (1): 245–53.

Aton, Matthew, Daniel McDonald, Jorge Cañardo Alastuey, et al. 2026.
“Scikit-Bio: A Fundamental Python Library for Biological Omic Data
Analysis.” Nature Methods 23 (2): 274–76.
