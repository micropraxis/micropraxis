# Convert a dataset comparison to a data frame

Flattens the per-group table of a dataset comparison, moving the group
labels into a column, for joining and plotting.

## Usage

``` r
# S3 method for class 'micropraxis_dataset_comparison'
as.data.frame(x, row.names = NULL, ...)
```

## Arguments

- x:

  A `micropraxis_dataset_comparison` object, as returned by
  [`dataset_comparison()`](https://micropraxis.github.io/micropraxis/dev/reference/dataset_comparison.md).

- row.names:

  Provide row names for the output data frame.

- ...:

  Any additional arguments to this function are ignored.

## Value

A data frame with one row per group: a `group` column with the group
label, followed by the columns of the `groups` field of `x`. When `x`
was made without `group_by`, it has the same columns and no rows.
