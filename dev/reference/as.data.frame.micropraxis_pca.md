# Convert a PCA result to a data frame

Returns the principal component scores as a data frame with one row per
sample, ready for plotting (e.g., with ggplot2). Join it to sample data
by the `sample_id` column to annotate the plot. Use the result's
`proportion_explained` field for the per-component proportion of
variance explained (e.g., for axis labels).

## Usage

``` r
# S3 method for class 'micropraxis_pca'
as.data.frame(x, row.names = NULL, ...)
```

## Arguments

- x:

  A `micropraxis_pca` object, as returned by
  [`pca()`](https://micropraxis.github.io/micropraxis/dev/reference/pca.md).

- row.names:

  Provide row names for the output data frame.

- ...:

  Any additional arguments to this function are ignored.

## Value

A data frame with a `sample_id` column followed by one column per
principal component (`pc1`, `pc2`, ...).
