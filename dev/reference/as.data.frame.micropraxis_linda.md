# Convert a linda object to a data frame

Convert a linda object to a data frame

## Usage

``` r
# S3 method for class 'micropraxis_linda'
as.data.frame(x, row.names = NULL, ...)
```

## Arguments

- x:

  A `micropraxis_linda` object.

- row.names:

  Provide row names for the output data frame.

- ...:

  Any additional arguments to this function are ignored.

## Value

A data frame with one row per feature and model term: a `feature_id`
column, a `term` column, then the columns of the tables in the
`differential_abundance` field of `x` (see
[`linda()`](https://micropraxis.github.io/micropraxis/dev/reference/linda.md)).
