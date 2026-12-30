# Describe the counts of each feature

Reports, for each feature, its total reads, how many samples it is
observed in, and how sparse it is.

## Usage

``` r
feature_statistics(x)

# Default S3 method
feature_statistics(x)

# S3 method for class 'micropraxis_dataset'
feature_statistics(x)
```

## Arguments

- x:

  A dataset of counts.

## Value

A data frame with one row per feature, in the order of `x`, with the
feature IDs as row names and these columns:

- `read_count`:

  Total reads for the feature.

- `sample_count`:

  Number of samples with a non-zero count for the feature.

- `sparsity`:

  Fraction of samples with a zero count for the feature.

## Details

`sparsity` is relative to the samples in `x` as it is when this function
is called, so filtering samples changes its denominator.

## See also

[`sample_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_statistics.md)
for the same table by sample.

## Examples

``` r
x <- do.call(micropraxis, moving_pictures)
feature_statistics(x) |> head()
#>                                  read_count sample_count  sparsity
#> 4b5eeb300368260019c1fbc7a3c718fc      11373           13 0.6176471
#> fe30ff0f71a38a39cf1717ec2be3a2fc       8929           16 0.5294118
#> d29fe3c70564fc0f69f2c03e0d1e5561       8622           25 0.2647059
#> 868528ca947bc57b69ffdf83e6b73bae       7663           10 0.7058824
#> 154709e160e8cada6bfb21115acc80f5       7412           13 0.6176471
#> 1d2e5f3444ca750c85302ceee2473331       7186           23 0.3235294
```
