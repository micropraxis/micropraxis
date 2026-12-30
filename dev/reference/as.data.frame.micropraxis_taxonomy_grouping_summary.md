# Convert a taxonomy grouping summary to a data frame

Flattens the per-group table of a taxonomy grouping summary, moving the
group labels into a column, for joining and plotting.

## Usage

``` r
# S3 method for class 'micropraxis_taxonomy_grouping_summary'
as.data.frame(x, row.names = NULL, ...)
```

## Arguments

- x:

  A `micropraxis_taxonomy_grouping_summary` object, as returned by
  [`taxonomy_grouping_summary()`](https://micropraxis.github.io/micropraxis/dev/reference/taxonomy_grouping_summary.md).

- row.names:

  Provide row names for the output data frame.

- ...:

  Any additional arguments to this function are ignored.

## Value

A data frame with one row per group of samples: a `group` column with
the group label, a `level` column with the taxonomy level, followed by
the columns of the `groups` field of `x`. When `x` was made without
`group_by`, it has the same columns and no rows.
