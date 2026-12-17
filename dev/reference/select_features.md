# Select features

Features can only be selected while the data are counts, so select
before
[`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md).
Each CLR value depends on every feature in its sample, so after dropping
features the remaining values would no longer be the CLR of the features
that remain.

## Usage

``` r
select_features(x, keep, drop_empty_samples = TRUE)

# Default S3 method
select_features(x, keep, drop_empty_samples = TRUE)

# S3 method for class 'micropraxis_dataset'
select_features(x, keep, drop_empty_samples = TRUE)
```

## Arguments

- x:

  A dataset of untransformed counts.

- keep:

  A character vector of feature IDs or numeric vector of feature indices
  to retain. At least two features must be selected. Indices must be
  whole numbers between 1 and the number of features; negative indices
  are not accepted (use
  [`filter_features()`](https://micropraxis.github.io/micropraxis/dev/reference/filter_features.md)
  to drop features). Duplicate values are an error. The order of `keep`
  is ignored: the result keeps the features in their original order.

- drop_empty_samples:

  Whether to drop samples that have zero counts in all remaining
  features. If `FALSE`, an error is raised when removing features leaves
  any such samples. The default is `TRUE`, unlike the `drop_empty_*`
  arguments of
  [`micropraxis()`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis.md):
  here the samples are left empty by the selection you asked for, so
  dropping them follows from it.

## Value

The filtered dataset, with its sample data and taxonomy subset to match
and a `"select_features"` step added to its provenance.
