# Apply Winsorization to the data

This procedure may introduce zeros into a count table that previously
had none. You may need to run a zero replacement method *after* running
this function. (This is similar to how LinDA does it internally:
Winsorize if the user requests it, then handle zeros.)

## Usage

``` r
winsorize(x, outlier_proportion)

# Default S3 method
winsorize(x, outlier_proportion)

# S3 method for class 'micropraxis_dataset'
winsorize(x, outlier_proportion)
```

## Arguments

- x:

  A dataset of untransformed counts, which must be whole numbers.

- outlier_proportion:

  The expected proportion of outliers, a single number at least 0 and
  less than 1. Values above the `1 - outlier_proportion` quantile of
  each feature will be winsorized. For reference, the default used in
  LinDA is 0.03.

## Value

The input dataset with outlier counts clipped and a `"winsorize"` step
added to its provenance.

## Details

A feature that is nonzero in fewer than about `outlier_proportion` of
the samples has all of its counts clipped to zero. If that would happen
to any feature, or leave any sample with all zero counts, `winsorize()`
stops with a `micropraxis_data_error` (see
[micropraxis_conditions](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md))
rather than dropping anything. Remove rare features first, for example
with
[`filter_features()`](https://micropraxis.github.io/micropraxis/dev/reference/filter_features.md).

Clipped values are rounded to whole numbers, as in LinDA, so the counts
must already be whole numbers; other counts are rejected.
