# Describe the counts of each group of samples

Reports, for each group of samples, its size, its total reads, and how
many features it contains. Use it for the group sizes that reporting
guidelines ask for.

## Usage

``` r
group_overview(x, group_by)

# Default S3 method
group_overview(x, group_by)

# S3 method for class 'micropraxis_dataset'
group_overview(x, group_by)
```

## Arguments

- x:

  A dataset of counts.

- group_by:

  The name of a sample data column. Each distinct value is a group.
  Groups are in factor level order for a factor, with unused levels left
  out, and otherwise in sorted order. The column must not contain `NA`;
  remove those samples first with
  [`filter_samples()`](https://micropraxis.github.io/micropraxis/dev/reference/filter_samples.md).

## Value

A data frame with one row per group, with the group labels as row names
and these columns:

- `sample_count`:

  Number of samples in the group.

- `read_count`:

  Total reads across the samples in the group.

- `observed_feature_count`:

  Number of features with a non-zero count in at least one sample of the
  group.

- `absent_feature_count`:

  Number of features with a zero count in every sample of the group.

- `absence`:

  Fraction of features absent from the group.

## Details

`absence` is the fraction of features that are zero in every sample of a
group. It is the part of the group's mean per-sample `sparsity` (see
[`group_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/group_statistics.md))
that is shared by the whole group. It tends to shrink as groups get
larger, since each added sample can observe more features, so take care
when comparing groups of very different sizes. All quantities describe
`x` as it is when this function is called.

## See also

[`group_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/group_statistics.md)
for the distribution of per-sample metrics within each group.

## Examples

``` r
x <- do.call(micropraxis, moving_pictures)
group_overview(x, group_by = "body_site")
#>           sample_count read_count observed_feature_count absent_feature_count
#> Gut                  8      59700                    186                  584
#> LeftPalm             8      27605                    412                  358
#> RightPalm            9      34309                    471                  299
#> Tongue               9      32193                     81                  689
#>             absence
#> Gut       0.7584416
#> LeftPalm  0.4649351
#> RightPalm 0.3883117
#> Tongue    0.8948052
```
