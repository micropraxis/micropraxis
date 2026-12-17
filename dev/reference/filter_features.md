# Filter Features

Features can only be filtered while the data are counts, so filter
before
[`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md).
Each CLR value depends on every feature in its sample, so after dropping
features the remaining values would no longer be the CLR of the features
that remain.

## Usage

``` r
filter_features(x, where, drop_empty_samples = TRUE)

# Default S3 method
filter_features(x, where, drop_empty_samples = TRUE)

# S3 method for class 'micropraxis_dataset'
filter_features(x, where, drop_empty_samples = TRUE)
```

## Arguments

- x:

  A dataset of untransformed counts.

- where:

  A logical vector or predicate function used to filter features. The
  result must retain at least two features. `NA` is not allowed.

- drop_empty_samples:

  Whether to drop samples that have zero counts in all remaining
  features. If `FALSE`, an error is raised when removing features leaves
  any such samples. The default is `TRUE`, unlike the `drop_empty_*`
  arguments of
  [`micropraxis()`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis.md):
  here the samples are left empty by the filter you asked for, so
  dropping them follows from it.

## Value

The filtered dataset, with its sample data and taxonomy subset to match
and a `"filter_features"` step added to its provenance.
