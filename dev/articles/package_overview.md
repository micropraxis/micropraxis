# Package Overview

``` r

library(micropraxis)
```

## Non-Public Functions & Methods

You should generally only use functions that are exported and included
in the public API of the package.

There is no way to prevent you from doing something like this:

``` r

invalid_alpha_object <- micropraxis:::new_alpha(
  values = letters,
  method = "my cool method",
  provenance = 1234
)
invalid_alpha_object
#> A micropraxis_alpha object with fields:
#>   $values  <character, length 26>
#>   $method  "my cool method"
```

However, that `alpha` object breaks all of the package’s invariants. To
illustrate this, we can use another internal function `validate_alpha`,
which checks a bunch of internal invariants that this class should
uphold.

``` r

invalid_alpha_object |> micropraxis:::validate_alpha()
```

While we only show this one example, you should consider it a general
rule: don’t use non-public functions or methods!

## How to read the statistics tables

[`sample_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_statistics.md),
[`feature_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/feature_statistics.md),
[`group_overview()`](https://micropraxis.github.io/micropraxis/dev/reference/group_overview.md),
and
[`group_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/group_statistics.md)
describe the counts of a dataset as it is when you call them. They
return ordinary data frames. When each row stands for one sample,
feature, or group, its ID or label is the row name rather than a column,
as elsewhere in base R.

This toy dataset has three samples in two cohorts. As in every dataset,
each sample and feature has at least one non-zero count.

``` r

toy_counts <- matrix(
  c(
    5, 1, 3, 1, 0,
    2, 0, 0, 0, 1,
    7, 0, 4, 0, 0
  ),
  nrow = 3,
  byrow = TRUE,
  dimnames = list(
    c("s1", "s2", "s3"),
    c("f1", "f2", "f3", "f4", "f5")
  )
)
toy_data <- micropraxis(
  counts = toy_counts,
  sample_data = data.frame(
    cohort = c("A", "A", "B"),
    row.names = rownames(toy_counts)
  )
)
```

[`sample_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_statistics.md)
and
[`feature_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/feature_statistics.md)
have one row per sample and per feature. `sparsity` is the fraction of
zero counts, measured against the dataset as it is now: filtering or
grouping features changes the denominator of a sample’s sparsity, and
filtering samples changes the denominator of a feature’s sparsity.

``` r

sample_statistics(toy_data)
#>    read_count feature_count sparsity
#> s1         10             4      0.2
#> s2          3             2      0.6
#> s3         11             2      0.6
feature_statistics(toy_data)
#>    read_count sample_count  sparsity
#> f1         14            3 0.0000000
#> f2          1            1 0.6666667
#> f3          7            2 0.3333333
#> f4          1            1 0.6666667
#> f5          1            1 0.6666667
```

[`group_overview()`](https://micropraxis.github.io/micropraxis/dev/reference/group_overview.md)
has one row per group: its size, its total reads, and how many features
it observes. These are the group sizes that reporting guidelines often
ask for.

``` r

group_overview(toy_data, group_by = "cohort")
#>   sample_count read_count observed_feature_count absent_feature_count absence
#> A            2         13                      5                    0     0.0
#> B            1         11                      2                    3     0.6
```

`absence` is the fraction of features that are zero in every sample of
the group. It tends to shrink as a group gets larger, since each added
sample can observe more features, so take care when comparing it across
groups of very different sizes. Cohort B has a single sample, so its
absence is the same as that sample’s sparsity.

[`group_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/group_statistics.md)
describes the distribution of the per-sample metrics within each group,
one row per group and metric. `observed_sparsity` measures each sample
against only the features its group observes, leaving out the features
counted in `absence`. With one sample, cohort B has a standard deviation
of `NA`.

``` r

group_statistics(toy_data, group_by = "cohort")
#>   group            metric minimum first_quartile median mean third_quartile
#> 1     A        read_count     3.0           4.75    6.5  6.5           8.25
#> 2     A     feature_count     2.0           2.50    3.0  3.0           3.50
#> 3     A          sparsity     0.2           0.30    0.4  0.4           0.50
#> 4     A observed_sparsity     0.2           0.30    0.4  0.4           0.50
#> 5     B        read_count    11.0          11.00   11.0 11.0          11.00
#> 6     B     feature_count     2.0           2.00    2.0  2.0           2.00
#> 7     B          sparsity     0.6           0.60    0.6  0.6           0.60
#> 8     B observed_sparsity     0.0           0.00    0.0  0.0           0.00
#>   maximum standard_deviation
#> 1    10.0          4.9497475
#> 2     4.0          1.4142136
#> 3     0.6          0.2828427
#> 4     0.6          0.2828427
#> 5    11.0                 NA
#> 6     2.0                 NA
#> 7     0.6                 NA
#> 8     0.0                 NA
```

Samples with `NA` in the grouping column are not dropped: the functions
stop with an error, so every sample is accounted for. You should remove
them first with
[`filter_samples()`](https://micropraxis.github.io/micropraxis/dev/reference/filter_samples.md),
which has the added benefit of also recording their removal in the
provenance.

To join a table with other data, or to plot it, it often helps to move
the row names into a column:

``` r

samples <- sample_statistics(toy_data)
data.frame(sample_id = rownames(samples), samples, row.names = NULL)
#>   sample_id read_count feature_count sparsity
#> 1        s1         10             4      0.2
#> 2        s2          3             2      0.6
#> 3        s3         11             2      0.6
```
