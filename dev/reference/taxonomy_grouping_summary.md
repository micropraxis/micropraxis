# Summarize what grouping features by taxonomy does

Reports what
[`group_features_by_taxonomy()`](https://micropraxis.github.io/micropraxis/dev/reference/group_features_by_taxonomy.md)
does to a dataset at a taxonomy level: how many features it starts with
and how many remain, and how many features and reads are unassigned at
that level. Use it to report an amalgamation step, as reporting
guidelines ask, including how unclassified features were handled and how
many were affected.

## Usage

``` r
taxonomy_grouping_summary(x, level, group_by = NULL)

# Default S3 method
taxonomy_grouping_summary(x, level, group_by = NULL)

# S3 method for class 'micropraxis_dataset'
taxonomy_grouping_summary(x, level, group_by = NULL)
```

## Arguments

- x:

  A dataset of counts with a taxonomy, whose features have not been
  grouped yet.

- level:

  The taxonomy level to group by, as for
  [`group_features_by_taxonomy()`](https://micropraxis.github.io/micropraxis/dev/reference/group_features_by_taxonomy.md).

- group_by:

  `NULL`, the default, to summarize only the dataset as a whole, or the
  name of a sample data column. Each distinct value is a group. Groups
  are in factor level order for a factor, with unused levels left out,
  and otherwise in sorted order. The column must not contain `NA`;
  remove those samples first with
  [`filter_samples()`](https://micropraxis.github.io/micropraxis/dev/reference/filter_samples.md).

## Value

A `micropraxis_taxonomy_grouping_summary` object (see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)),
a list with these fields:

- `level`:

  The taxonomy level, a single string.

- `overall`:

  A data frame with one row and these columns:

  `feature_count_before`, `feature_count_after`

  :   Number of features before and after grouping.

  `unassigned_feature_count_before`, `unassigned_feature_count_after`

  :   Number of features unassigned at `level` before and after
      grouping.

  `read_count`

  :   Total reads, which grouping doesn't change.

  `unassigned_read_count`

  :   Reads in features unassigned at `level`.

  `unassigned_read_fraction`

  :   The fraction of reads in features unassigned at `level`.

- `groups`:

  `NULL` when `group_by` is `NULL`. Otherwise, a data frame with one row
  per group of samples, with the group labels as row names and these
  columns:

  `sample_count`

  :   Number of samples in the group.

  `read_count`

  :   Total reads across the samples of the group.

  `observed_feature_count_before`, `observed_feature_count_after`

  :   Number of features with a non-zero count in at least one sample of
      the group, before and after grouping.

  `unassigned_read_count`

  :   Reads of the group in features unassigned at `level`.

  `unassigned_read_fraction`

  :   The fraction of the group's reads in features unassigned at
      `level`.

## Details

Run it on the dataset you group, before or after grouping it. The
summary is computed from the same mapping of features to groups that
[`group_features_by_taxonomy()`](https://micropraxis.github.io/micropraxis/dev/reference/group_features_by_taxonomy.md)
uses, so the two always agree.

Grouping joins each feature's taxonomy path down to `level`, so every
distinct path becomes one feature. A feature is unassigned at `level`
when its entry there is `NA`, whatever its higher levels hold:
`"Bacteria;NA;NA"` and `"Bacteria;Bacillota;NA"` are both unassigned at
the third level. Unassigned features are not dropped. Those with the
same path are grouped together, so unassigned features under different
parents give different features after grouping, and
`unassigned_feature_count_after` counts them.

The level, and the method, are recorded in the provenance of the grouped
dataset. Like
[`dataset_comparison()`](https://micropraxis.github.io/micropraxis/dev/reference/dataset_comparison.md),
the summary itself has no provenance.

## See also

[`dataset_comparison()`](https://micropraxis.github.io/micropraxis/dev/reference/dataset_comparison.md)
for reporting filtering steps.

## Examples

``` r
x <- do.call(micropraxis, moving_pictures)

grouping_summary <- taxonomy_grouping_summary(
  x,
  level = "genus",
  group_by = "body_site"
)
grouping_summary
#> A micropraxis taxonomy grouping summary at level "genus":
#>              features: 770 -> 158
#>   unassigned features: 545 -> 80
#>      unassigned reads: 57534 of 153807 (37.4%)
#> 
#> By group:
#>           samples observed features unassigned reads      
#> Gut       8       186 ->  41        14466 of 59700 (24.2%)
#> LeftPalm  8       412 -> 117        11727 of 27605 (42.5%)
#> RightPalm 9       471 -> 133        13307 of 34309 (38.8%)
#> Tongue    9        81 ->  37        18034 of 32193 (56.0%)

# The grouping it describes:
grouped <- group_features_by_taxonomy(x, level = "genus")
```
