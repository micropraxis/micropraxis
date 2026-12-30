# Describe the per-sample metrics within each group of samples

Summarizes the distribution, across the samples of each group, of the
per-sample metrics of
[`sample_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_statistics.md),
plus `observed_sparsity`.

## Usage

``` r
group_statistics(x, group_by)

# Default S3 method
group_statistics(x, group_by)

# S3 method for class 'micropraxis_dataset'
group_statistics(x, group_by)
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

A data frame with one row per group and metric, with these columns:

- `group`:

  The group label. Groups are in the order described for `group_by`.

- `metric`:

  The per-sample metric, in this order within each group: `read_count`,
  `feature_count`, and `sparsity`, as in
  [`sample_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_statistics.md),
  then `observed_sparsity`.

- `minimum`, `first_quartile`, `median`, `mean`, `third_quartile`,
  `maximum`, `standard_deviation`:

  The distribution of the metric across the samples of the group. The
  quartiles are those of
  [`quantile()`](https://rdrr.io/r/stats/quantile.html) with its default
  method. `standard_deviation` is `NA` for a group with one sample.

The rows are not named, since each stands for a group and metric pair.

## Details

`sparsity` is relative to all features in `x` as it is when this
function is called. `observed_sparsity` is relative only to the features
observed in at least one sample of the group, so it leaves out features
the whole group lacks (see `absence` in
[`group_overview()`](https://micropraxis.github.io/micropraxis/dev/reference/group_overview.md)).

## See also

[`group_overview()`](https://micropraxis.github.io/micropraxis/dev/reference/group_overview.md)
for group sizes and totals.

## Examples

``` r
x <- do.call(micropraxis, moving_pictures)
group_statistics(x, group_by = "body_site")
#>        group            metric      minimum first_quartile       median
#> 1        Gut        read_count 6388.0000000   6928.5000000 7471.5000000
#> 2        Gut     feature_count   44.0000000     62.5000000   67.5000000
#> 3        Gut          sparsity    0.8896104      0.9035714    0.9123377
#> 4        Gut observed_sparsity    0.5430108      0.6008065    0.6370968
#> 5   LeftPalm        read_count 1419.0000000   2961.7500000 3559.5000000
#> 6   LeftPalm     feature_count   46.0000000     56.2500000   96.0000000
#> 7   LeftPalm          sparsity    0.8155844      0.8535714    0.8753247
#> 8   LeftPalm observed_sparsity    0.6553398      0.7263350    0.7669903
#> 9  RightPalm        read_count  897.0000000    969.0000000 1225.0000000
#> 10 RightPalm     feature_count   20.0000000     40.0000000   46.0000000
#> 11 RightPalm          sparsity    0.7012987      0.8155844    0.9402597
#> 12 RightPalm observed_sparsity    0.5116773      0.6985138    0.9023355
#> 13    Tongue        read_count 1792.0000000   1953.0000000 2227.0000000
#> 14    Tongue     feature_count   21.0000000     26.0000000   28.0000000
#> 15    Tongue          sparsity    0.9337662      0.9441558    0.9636364
#> 16    Tongue observed_sparsity    0.3703704      0.4691358    0.6543210
#>            mean third_quartile      maximum standard_deviation
#> 1  7462.5000000   7938.2500000 8702.0000000       7.949101e+02
#> 2    67.6250000     74.2500000   85.0000000       1.273844e+01
#> 3     0.9121753      0.9188312    0.9428571       1.654343e-02
#> 4     0.6364247      0.6639785    0.7634409       6.848624e-02
#> 5  3450.6250000   4163.2500000 5061.0000000       1.168111e+03
#> 6    90.2500000    112.7500000  142.0000000       3.566010e+01
#> 7     0.8827922      0.9269481    0.9402597       4.631182e-02
#> 8     0.7809466      0.8634709    0.8883495       8.655365e-02
#> 9  3812.1111111   8340.0000000 9820.0000000       4.139596e+03
#> 10   85.5555556    142.0000000  230.0000000       7.336060e+01
#> 11    0.8888889      0.9480519    0.9740260       9.527351e-02
#> 12    0.8183534      0.9150743    0.9575372       1.557550e-01
#> 13 3577.0000000   5980.0000000 6953.0000000       2.290804e+03
#> 14   32.6666667     43.0000000   51.0000000       1.096586e+01
#> 15    0.9575758      0.9662338    0.9727273       1.424137e-02
#> 16    0.5967078      0.6790123    0.7407407       1.353809e-01
```
