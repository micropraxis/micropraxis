# Filter samples

Samples can only be filtered while the data are counts, so filter before
[`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md).
`drop_empty_features` treats a feature that is zero in every remaining
sample as absent, but in CLR data such a feature sits at the geometric
mean of every sample and is not absent at all.

## Usage

``` r
filter_samples(x, where, drop_empty_features = TRUE)

# Default S3 method
filter_samples(x, where, drop_empty_features = TRUE)

# S3 method for class 'micropraxis_dataset'
filter_samples(x, where, drop_empty_features = TRUE)
```

## Arguments

- x:

  A dataset of untransformed counts.

- where:

  A logical vector or predicate function used to filter samples. `NA` is
  not allowed; use `%in%` or `!is.na()` to decide what happens to
  samples with missing values.

- drop_empty_features:

  Whether to drop features that have zero counts in all remaining
  samples. If `FALSE`, an error is raised when removing samples leaves
  any such features. The default is `TRUE`, unlike the `drop_empty_*`
  arguments of
  [`micropraxis()`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis.md):
  here the features are left empty by the filter you asked for, so
  dropping them follows from it.

## Value

The filtered dataset, with its sample data and taxonomy subset to match
and a `"filter_samples"` step added to its provenance.
