# Reporting Data Processing

``` r

library(micropraxis)
```

Reporting guidelines for microbiome studies, such as STORMS (Mirzayi et
al. 2021), ask that each processing step be reported along with its
effect on the data, e.g., how many samples and features it removed, and
whether it affected some groups of samples more than others. For a step
that groups features by taxonomy, you should probably report the
grouping level and how the unclassified features were handled and how
many were affected.

Micropraxis can help you report these numbers. To do so, keep the
datasets before and after each step you want to report, and pass them to
the reporting functions:

- [`group_overview()`](https://micropraxis.github.io/micropraxis/dev/reference/group_overview.md)
  gives the size of each group of samples in one dataset.
- [`dataset_comparison()`](https://micropraxis.github.io/micropraxis/dev/reference/dataset_comparison.md)
  reports how a dataset changed when samples or features were removed.
- [`taxonomy_grouping_summary()`](https://micropraxis.github.io/micropraxis/dev/reference/taxonomy_grouping_summary.md)
  reports what grouping features by taxonomy does.

You can then use the outputs to write up the results of certain
preprocessing steps, along with reasoning and support for each step.

In this vignette, we work through a small example using the
`moving_pictures` data, grouping samples by body site.

``` r

raw <- do.call(micropraxis, moving_pictures)
raw
#> A micropraxis dataset:
#>      count data -- 34 samples, 770 features
#>     sample data -- 3 variables
#>   taxonomy data -- present
```

## Group sizes

Start with the size of each group, the kind of numbers that often go
into a first table of a paper.

``` r

group_overview(raw, group_by = "body_site")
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

## Filtering steps

Each step gets its own dataset, so it can be compared with the one
before it. First, remove samples with fewer than 1,500 reads.

``` r

deep_enough <- filter_samples(raw, where = rowSums(raw$counts) >= 1500)
```

Then remove features present in fewer than 10% of the remaining samples.

``` r

# Number of samples each feature was observed in
n_samples_observed <- colSums(deep_enough$counts > 0)

# Proportion of samples each feature was observed in
prevalence <- n_samples_observed / nrow(deep_enough$counts)

# Keep features observed in at least 10% of samples
prevalent <- filter_features(deep_enough, where = prevalence >= 0.1)
```

Now, let’s compare each dataset with the one it came from:

``` r

depth_step <- dataset_comparison(raw, deep_enough, group_by = "body_site")
depth_step
#> A micropraxis dataset comparison:
#>    samples: 34 -> 27
#>   features: 770 -> 745
#>      reads: 153807 -> 145983
#> 
#> By group:
#>           samples reads          observed features lost features
#> Gut       8 -> 8  59700 -> 59700 186 -> 186         0 ( 0.0%)   
#> LeftPalm  8 -> 7  27605 -> 26186 412 -> 398        14 ( 3.4%)   
#> RightPalm 9 -> 3  34309 -> 27904 471 -> 389        82 (17.4%)   
#> Tongue    9 -> 9  32193 -> 32193  81 ->  81         0 ( 0.0%)
```

The depth filter removed samples from some body sites and not others.
The removed samples are listed by ID:

``` r

depth_step$removed_sample_ids
#> [1] "L2S309" "L3S242" "L3S294" "L3S313" "L3S341" "L3S360" "L3S378"
```

Removing samples can also change which features each group observes. A
feature that was observed in a group before can be lost to it in two
ways:

- it was removed from the table, because the empty features left by a
  filter are dropped (`removed_feature_count`), or
- it remains in the table, observed in other groups, but none of the
  group’s remaining samples have it
  (`no_longer_observed_feature_count`).

``` r

depth_step$groups[,
  c("removed_feature_count", "no_longer_observed_feature_count"),
  drop = FALSE
]
#>           removed_feature_count no_longer_observed_feature_count
#> Gut                           0                                0
#> LeftPalm                      9                                5
#> RightPalm                    17                               65
#> Tongue                        0                                0
```

``` r

prevalence_step <- dataset_comparison(
  deep_enough,
  prevalent,
  group_by = "body_site"
)
prevalence_step
#> A micropraxis dataset comparison:
#>    samples: 27 -> 27
#>   features: 745 -> 254
#>      reads: 145983 -> 132961
#> 
#> By group:
#>           samples reads          observed features lost features
#> Gut       8 -> 8  59700 -> 56279 186 -> 103         83 (44.6%)  
#> LeftPalm  7 -> 7  26186 -> 22030 398 -> 162        236 (59.3%)  
#> RightPalm 3 -> 3  27904 -> 22714 389 -> 148        241 (62.0%)  
#> Tongue    9 -> 9  32193 -> 31938  81 ->  66         15 (18.5%)
```

The prevalence filter removed most features, but they were mostly rare
ones, so most of the reads still remain. As you can see, the groups lost
very different shares of the features observed in them.

You can also report all the steps together by comparing the first and
last datasets. Any chain of filtering steps can be compared this way.

``` r

dataset_comparison(raw, prevalent, group_by = "body_site")
#> A micropraxis dataset comparison:
#>    samples: 34 -> 27
#>   features: 770 -> 254
#>      reads: 153807 -> 132961
#> 
#> By group:
#>           samples reads          observed features lost features
#> Gut       8 -> 8  59700 -> 56279 186 -> 103         83 (44.6%)  
#> LeftPalm  8 -> 7  27605 -> 22030 412 -> 162        250 (60.7%)  
#> RightPalm 9 -> 3  34309 -> 22714 471 -> 148        323 (68.6%)  
#> Tongue    9 -> 9  32193 -> 31938  81 ->  66         15 (18.5%)
```

By the way, `group_by` is optional. Without it, only the overall change
and the removed IDs are reported, which can be useful for a dataset
without a natural grouping.

## Grouping features by taxonomy

Grouping features by taxonomy merges features rather than removing them,
so it has its own report. Run it on the dataset you are about to group:

``` r

genus_summary <- taxonomy_grouping_summary(
  prevalent,
  level = "genus",
  group_by = "body_site"
)
genus_summary
#> A micropraxis taxonomy grouping summary at level "genus":
#>              features: 254 -> 77
#>   unassigned features: 153 -> 34
#>      unassigned reads: 46004 of 132961 (34.6%)
#> 
#> By group:
#>           samples observed features unassigned reads      
#> Gut       8       103 -> 32         11775 of 56279 (20.9%)
#> LeftPalm  7       162 -> 65          8812 of 22030 (40.0%)
#> RightPalm 3       148 -> 62          7494 of 22714 (33.0%)
#> Tongue    9        66 -> 32         17923 of 31938 (56.1%)

by_genus <- group_features_by_taxonomy(prevalent, level = "genus")
```

The summary uses the same mapping of features to genera as
[`group_features_by_taxonomy()`](https://micropraxis.github.io/micropraxis/dev/reference/group_features_by_taxonomy.md),
so its counts match the grouped dataset. A feature is unassigned at the
genus level when its genus is `NA`, even if its family, or a higher
level, is also `NA`. Unassigned features are kept: those with the same
path down to the genus level are merged into one feature, whose ID ends
in `NA`.

``` r

grep(";NA$", feature_ids(by_genus), value = TRUE) |> head(3)
#> [1] "Bacteria;Proteobacteria;Betaproteobacteria;Neisseriales;Neisseriaceae;NA"
#> [2] "Bacteria;NA;NA;NA;NA;NA"                                                 
#> [3] "Bacteria;Proteobacteria;Gammaproteobacteria;NA;NA;NA"
```

## Putting it into words

Each report is a list of data frames, so its numbers can go straight
into the text of a report. For example, with a small helper to format
percentages:

``` r

percent <- function(fraction) sprintf("%.1f%%", 100 * fraction)

prevalence_overall <- prevalence_step$overall
prevalence_groups <- prevalence_step$groups
most_affected <- rownames(prevalence_groups)[
  which.max(prevalence_groups$lost_feature_fraction)
]
genus_overall <- genus_summary$overall
```

You might write out a paragraph that looks something like this:

> Samples with fewer than 1,500 reads were removed, reducing the table
> from 34 to 27 samples (Gut: 8 to 8; LeftPalm: 8 to 7; RightPalm: 9 to
> 3; Tongue: 9 to 9). Features present in fewer than 10% of samples were
> then removed, reducing the table from 745 to 254 features while
> keeping 91.1% of reads. This disproportionately affected the RightPalm
> samples, in which 62.0% of the features observed before filtering were
> no longer retained. Features were then grouped by their taxonomy down
> to the genus level, giving 77 genera from 254 features. Features
> without a genus assignment (153 features, 34.6% of reads) were kept,
> grouped by their assignment at higher levels into 34 features.

(Depending on where you’re reading this document, you may or may not be
able to see that most of the numbers in the above paragraph were
interpolated directly into the R Markdown document without having to
manually type them in. Neat!)

Finally, to get a report as a single table, for example, for a
supplement, you can use
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html). It puts
the group labels in a column.

``` r

as.data.frame(prevalence_step)
#>       group sample_count_before sample_count_after read_count_before
#> 1       Gut                   8                  8             59700
#> 2  LeftPalm                   7                  7             26186
#> 3 RightPalm                   3                  3             27904
#> 4    Tongue                   9                  9             32193
#>   read_count_after observed_feature_count_before observed_feature_count_after
#> 1            56279                           186                          103
#> 2            22030                           398                          162
#> 3            22714                           389                          148
#> 4            31938                            81                           66
#>   removed_feature_count no_longer_observed_feature_count lost_feature_fraction
#> 1                    83                                0             0.4462366
#> 2                   236                                0             0.5929648
#> 3                   241                                0             0.6195373
#> 4                    15                                0             0.1851852
```

## Let us know what you need!

If you find yourself needing to calculate some numbers for reporting
manually, let us know in the [micropraxis
issues](https://github.com/micropraxis/micropraxis/issues), please! It
may be a good candidate to include in the reports micropraxis can
generate.

## References

Mirzayi, Chloe, Audrey Renson, Genomic Standards Consortium, et
al. 2021. “Reporting Guidelines for Human Microbiome Research: The
STORMS Checklist.” Nature Medicine 27 (11): 1885-92.
