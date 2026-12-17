# Convert alpha diversity to a data frame

Returns alpha diversity as a data frame with one row per sample, ready
for plotting (e.g., with ggplot2). Join it to sample data by the
`sample_id` column to annotate the plot. The `method` column records the
diversity index, so data frames from different indices can be stacked
with [`rbind()`](https://rdrr.io/r/base/cbind.html) into one long table.

## Usage

``` r
# S3 method for class 'micropraxis_alpha'
as.data.frame(x, row.names = NULL, ...)

# S3 method for class 'micropraxis_quantified_alpha'
as.data.frame(x, row.names = NULL, ...)
```

## Arguments

- x:

  A `micropraxis_alpha` or `micropraxis_quantified_alpha` object, as
  returned by
  [`shannon()`](https://micropraxis.github.io/micropraxis/dev/reference/shannon.md).

- row.names:

  Provide row names for the output data frame.

- ...:

  Any additional arguments to this function are ignored.

## Value

A data frame with these columns:

- `sample_id`:

  The sample ID.

- `method`:

  The name of the diversity index, such as `"shannon"`.

- `value`:

  The sample's alpha diversity.

For a `micropraxis_quantified_alpha` object, there is also:

- `variance`:

  The variance of the sample's alpha diversity, from the `variances`
  field of `x`.
