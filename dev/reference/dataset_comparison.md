# Compare a dataset with a subset of it

Reports how a dataset changed when samples and features were removed
from it, overall and within each group of samples. Use it to report the
impact of each filtering step, as reporting guidelines ask: how many
samples, features, and reads remain, and how much each group was
affected.

## Usage

``` r
dataset_comparison(before, after, group_by = NULL)

# Default S3 method
dataset_comparison(before, after, group_by = NULL)

# S3 method for class 'micropraxis_dataset'
dataset_comparison(before, after, group_by = NULL)
```

## Arguments

- before:

  A dataset of counts.

- after:

  A dataset of counts that is a subset of `before`.

- group_by:

  `NULL`, the default, to compare only the datasets as a whole, or the
  name of a sample data column of `before`. Each distinct value is a
  group. Groups are in factor level order for a factor, with unused
  levels left out, and otherwise in sorted order. The column must not
  contain `NA`, and must have the same values in `after` for the samples
  it keeps.

## Value

A `micropraxis_dataset_comparison` object (see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)),
a list with these fields:

- `overall`:

  A data frame with one row and the columns `sample_count_before`,
  `sample_count_after`, `feature_count_before`, `feature_count_after`,
  `read_count_before`, and `read_count_after`.

- `groups`:

  `NULL` when `group_by` is `NULL`. Otherwise, a data frame with one row
  per group of `before`, with the group labels as row names and these
  columns:

  `sample_count_before`, `sample_count_after`

  :   Number of samples in the group.

  `read_count_before`, `read_count_after`

  :   Total reads across the samples of the group.

  `observed_feature_count_before`, `observed_feature_count_after`

  :   Number of features with a non-zero count in at least one sample of
      the group.

  `removed_feature_count`

  :   Number of features observed in the group before that were removed
      from the dataset.

  `no_longer_observed_feature_count`

  :   Number of features observed in the group before that remain in the
      dataset but are no longer observed in the group.

  `lost_feature_fraction`

  :   The fraction of the features observed in the group before that are
      no longer observed in it, for either reason.

- `removed_sample_ids`:

  A character vector of the IDs of the samples of `before` that are not
  in `after`, in the order of `before`.

- `removed_feature_ids`:

  A character vector of the IDs of the features of `before` that are not
  in `after`, in the order of `before`.

## Details

Keep the datasets you want to report on, and compare them. `before` and
`after` can be one step apart, or several, so you can report each step
or a whole chain at once.

`after` must be a subset of `before`: the same data with some samples or
features removed, as by
[`filter_samples()`](https://micropraxis.github.io/micropraxis/dev/reference/filter_samples.md),
[`filter_features()`](https://micropraxis.github.io/micropraxis/dev/reference/filter_features.md),
[`select_samples()`](https://micropraxis.github.io/micropraxis/dev/reference/select_samples.md),
and
[`select_features()`](https://micropraxis.github.io/micropraxis/dev/reference/select_features.md),
including samples or features they drop because they were left empty.
This is checked through the data, not the provenance: `after` must hold
no sample or feature that `before` doesn't, and its counts must equal
those of `before` for the samples and features it keeps. (This is
checked for you.) Datasets whose features were grouped with
[`group_features_by_taxonomy()`](https://micropraxis.github.io/micropraxis/dev/reference/group_features_by_taxonomy.md),
or whose counts were changed, for example by zero replacement, can't be
compared this way. To report on a grouping, use
[`taxonomy_grouping_summary()`](https://micropraxis.github.io/micropraxis/dev/reference/taxonomy_grouping_summary.md).
A dataset compared with itself reports no change.

With `group_by`, the change is also reported within each group of
samples. Groups always come from `before`. A group whose samples were
all removed still appears, with no samples after.

A feature observed in a group before can be lost to it in two ways: it
was removed from the dataset, or it remains but none of the group's
remaining samples have it, for example because the samples that had it
were removed. These are counted separately.

The comparison has no provenance, since it describes two datasets rather
than an analysis step. Each dataset's own provenance records how it was
made.

## See also

[`group_overview()`](https://micropraxis.github.io/micropraxis/dev/reference/group_overview.md)
for the group sizes of a single dataset.

## Examples

``` r
raw <- do.call(micropraxis, moving_pictures)

# Keep features observed in at least 10% of samples.
prevalence <- colMeans(raw$counts > 0)
filtered <- filter_features(raw, where = prevalence >= 0.1)

comparison <- dataset_comparison(raw, filtered, group_by = "body_site")
comparison
#> A micropraxis dataset comparison:
#>    samples: 34 -> 34
#>   features: 770 -> 204
#>      reads: 153807 -> 133408
#> 
#> By group:
#>           samples reads          observed features lost features
#> Gut       8 -> 8  59700 -> 52497 186 ->  73        113 (60.8%)  
#> LeftPalm  8 -> 8  27605 -> 22836 412 -> 145        267 (64.8%)  
#> RightPalm 9 -> 9  34309 -> 26321 471 -> 164        307 (65.2%)  
#> Tongue    9 -> 9  32193 -> 31754  81 ->  58         23 (28.4%)  

# Features present in fewer than 10% of samples were removed, reducing the
# table from this many features ...
comparison$overall$feature_count_before
#> [1] 770
# ... to this many,
comparison$overall$feature_count_after
#> [1] 204
# and each body site lost this fraction of the features observed in it.
comparison$groups[, "lost_feature_fraction", drop = FALSE]
#>           lost_feature_fraction
#> Gut                   0.6075269
#> LeftPalm              0.6480583
#> RightPalm             0.6518047
#> Tongue                0.2839506
```
