# Convert proportionality to a data frame

Flattens the `values` matrix of a proportionality object into one row
per pair of features, ready for plotting (e.g., with ggplot2). Each
unordered pair appears once, and a feature is never paired with itself.
Use the `values` field of `x` for the full matrix (e.g., for a heatmap).

## Usage

``` r
# S3 method for class 'micropraxis_proportionality'
as.data.frame(x, row.names = NULL, ...)
```

## Arguments

- x:

  A `micropraxis_proportionality` object, as returned by
  [`symmetric_phi()`](https://micropraxis.github.io/micropraxis/dev/reference/symmetric_phi.md).

- row.names:

  Provide row names for the output data frame.

- ...:

  Any additional arguments to this function are ignored.

## Value

A data frame with these columns:

- `feature_id_1`, `feature_id_2`:

  The feature IDs of the pair. `feature_id_1` comes before
  `feature_id_2` in the feature order of `x`, and rows are ordered by
  `feature_id_1`, then by `feature_id_2`.

- `method`:

  The name of the proportionality measure, such as `"symmetric_phi"`.

- `value`:

  The proportionality of the two features. Degenerate pairs are `Inf`,
  as in the `values` field of `x`.

- `discovery`:

  `TRUE` when `value` is strictly less than the `cutoff` field of `x`,
  so the pair counts as a discovery, and `FALSE` otherwise. It is `NA`
  for every pair when `cutoff` is `NA`.

## Details

To annotate the plot, for example with taxonomy, join the data frame to
the feature annotations twice, once by `feature_id_1` and once by
`feature_id_2`.
