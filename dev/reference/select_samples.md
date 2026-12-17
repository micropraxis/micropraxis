# Select samples

Samples can only be selected while the data are counts, so select before
[`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md).
`drop_empty_features` treats a feature that is zero in every remaining
sample as absent, but in CLR data such a feature sits at the geometric
mean of every sample and is not absent at all.

## Usage

``` r
select_samples(x, keep, drop_empty_features = TRUE)

# Default S3 method
select_samples(x, keep, drop_empty_features = TRUE)

# S3 method for class 'micropraxis_dataset'
select_samples(x, keep, drop_empty_features = TRUE)
```

## Arguments

- x:

  A dataset of untransformed counts.

- keep:

  A character vector of sample IDs or numeric vector of sample indices
  to retain. At least one sample must be selected. Indices must be whole
  numbers between 1 and the number of samples; negative indices are not
  accepted (use
  [`filter_samples()`](https://micropraxis.github.io/micropraxis/dev/reference/filter_samples.md)
  to drop samples). Duplicate values are an error. The order of `keep`
  is ignored: the result keeps the samples in their original order.

- drop_empty_features:

  Whether to drop features that have zero counts in all remaining
  samples. If `FALSE`, an error is raised when removing samples leaves
  any such features. The default is `TRUE`, unlike the `drop_empty_*`
  arguments of
  [`micropraxis()`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis.md):
  here the features are left empty by the selection you asked for, so
  dropping them follows from it.

## Value

The filtered dataset, with its sample data and taxonomy subset to match
and a `"select_samples"` step added to its provenance.
