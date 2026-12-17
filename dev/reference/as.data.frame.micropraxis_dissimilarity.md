# Convert dissimilarity to a data frame

Returns dissimilarity as a data frame with one row per pair of distinct
samples, ready for plotting (e.g., with ggplot2). Each unordered pair
appears once, and a sample is never paired with itself, so that
summaries such as within-group and between-group distances count every
pair exactly once. Use the `values` field of `x` for the full matrix
(e.g., for a heatmap).

## Usage

``` r
# S3 method for class 'micropraxis_dissimilarity'
as.data.frame(x, row.names = NULL, ...)

# S3 method for class 'micropraxis_quantified_dissimilarity'
as.data.frame(x, row.names = NULL, ...)
```

## Arguments

- x:

  A `micropraxis_dissimilarity` or
  `micropraxis_quantified_dissimilarity` object, as returned by
  [`aitchison_distance()`](https://micropraxis.github.io/micropraxis/dev/reference/aitchison_distance.md).

- row.names:

  Provide row names for the output data frame.

- ...:

  Any additional arguments to this function are ignored.

## Value

A data frame with these columns:

- `sample_id_1`, `sample_id_2`:

  The sample IDs of the pair. `sample_id_1` comes before `sample_id_2`
  in the sample order of `x`, and rows are ordered by `sample_id_1`,
  then by `sample_id_2`.

- `method`:

  The name of the dissimilarity measure, such as `"aitchison"`.

- `value`:

  The dissimilarity between the two samples.

For a `micropraxis_quantified_dissimilarity` object, there is also:

- `variance`:

  The variance of the dissimilarity, from the `variances` field of `x`.

With a single sample there are no pairs, so the data frame has no rows.

## Details

To annotate the plot, join the data frame to sample data twice, once by
`sample_id_1` and once by `sample_id_2`. The `method` column records the
dissimilarity measure, so data frames from different measures can be
stacked with [`rbind()`](https://rdrr.io/r/base/cbind.html) into one
long table.
