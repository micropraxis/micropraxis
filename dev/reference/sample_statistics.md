# Describe the counts of each sample

Reports, for each sample, its total reads, how many features it
contains, and how sparse it is.

## Usage

``` r
sample_statistics(x)

# Default S3 method
sample_statistics(x)

# S3 method for class 'micropraxis_dataset'
sample_statistics(x)
```

## Arguments

- x:

  A dataset of counts.

## Value

A data frame with one row per sample, in the order of `x`, with the
sample IDs as row names and these columns:

- `read_count`:

  Total reads in the sample.

- `feature_count`:

  Number of features with a non-zero count in the sample.

- `sparsity`:

  Fraction of features with a zero count in the sample.

## Details

`sparsity` is relative to the features in `x` as it is when this
function is called, so filtering or grouping features changes its
denominator.

## See also

[`feature_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/feature_statistics.md)
for the same table by feature.

## Examples

``` r
x <- do.call(micropraxis, moving_pictures)
sample_statistics(x) |> head()
#>        read_count feature_count  sparsity
#> L1S105       7780            63 0.9181818
#> L1S140       7163            65 0.9155844
#> L1S208       8152            85 0.8896104
#> L1S257       6388            81 0.8948052
#> L1S281       6615            72 0.9064935
#> L1S57        8702            70 0.9090909
```
