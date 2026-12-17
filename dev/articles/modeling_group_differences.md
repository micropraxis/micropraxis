# Modeling Group Differences

``` r

library(ggplot2)
library(micropraxis)
```

We use natural-log CLR values. This log-base choice sets the scale of
the CLR distances used in the group comparisons. The CLR transform is
undefined for zeros, so replace them with a constant first.

``` r

set.seed(324987)

# `new_timer()` is an internal helper for timing vignette chunks, not part of
# the public API, hence `:::`. Don't use it in your own code.
timer <- micropraxis:::new_timer()

x <- micropraxis(
  counts = moving_pictures$counts,
  sample_data = moving_pictures$sample_data
) |>
  replace_zeros_constant(zero_replacement_value = 0.5) |>
  clr(log_base = exp(1))
```

## PERMDISP

``` r

y <- permdisp(
  x,
  grouping_variable = "body_site",
  permutation_count = 250,
  ordination_maximum_dimensions = 10
)
```

Plots!

You may want to visually compare the dinstances to group centroids
within each group. If they look a lot different, then the permdisp test
will probably indicate a significant difference between group
dispersions.

``` r

y$group_distances |>
  ggplot(aes(y = distance, x = group, fill = group)) +
  geom_boxplot() +
  ylab("Distance to Group Centroid") +
  xlab("Body Site") +
  labs(fill = "Body Site")
```

![](modeling_group_differences_files/figure-html/unnamed-chunk-4-1.png)

What’s the p-value for the test?

``` r

y$p_value
#> [1] 0.003984064
```

That’s less than the commonly used critical value of 0.05, so we reject
the null hypothesis that there is homogeneity of group variances.

If you want to take a look at the null distribution of F-values you can
do that. The histogram shows the permuted F-values. The dashed line is
the observed F-value.

``` r

data.frame(f_null = y$f_value_null_distribution) |>
  ggplot(aes(x = f_null)) +
  geom_histogram() +
  geom_vline(
    xintercept = y$f_value,
    linetype = "dashed",
    color = "#666"
  ) +
  xlab("F-value") +
  ylab("Count")
#> `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
```

![](modeling_group_differences_files/figure-html/unnamed-chunk-6-1.png)

Okay, so the permdisp output gives us a high F-value (which tells us
that the variance between body sites is higher than variance within body
sites), and the permutation test shows that this F-value is higher than
we would expect to see by random chance.

Finally, you may want to take a look at the ordination along with the
centroids. Here’s how you can do it.

``` r

ordination_data <- data.frame(
  Sample = rownames(y$sample_scores),

  pc1 = y$sample_scores[, "pc1"],
  pc2 = y$sample_scores[, "pc2"],

  row.names = rownames(y$sample_scores)
)

ordination_data <- merge(ordination_data, x$sample_data, by = "row.names")

centroid_data <- data.frame(
  body_site = rownames(y$centroids),
  pc1 = y$centroids[, "pc1"],
  pc2 = y$centroids[, "pc2"]
)

ordination_data <- merge(
  ordination_data,
  centroid_data,
  by = "body_site",
  suffixes = c("", "_centroid")
)

ordination_data |>
  ggplot() +

  # Line segments connecting sample means to the centroid means
  geom_segment(aes(
    x = pc1,
    xend = pc1_centroid,
    y = pc2,
    yend = pc2_centroid,
    color = body_site
  )) +

  # Centroid points
  geom_point(
    aes(x = pc1, y = pc2, size = "Centroid", color = body_site),
    data = centroid_data
  ) +

  # Sample points
  geom_point(aes(x = pc1, y = pc2, color = body_site, size = "Sample")) +
  coord_cartesian(ratio = 1) +
  labs(color = "Body Site") +
  scale_size_manual(name = "Which", values = c("Sample" = 1, "Centroid" = 4)) +
  theme_classic()
```

![](modeling_group_differences_files/figure-html/unnamed-chunk-7-1.png)

## PERMANOVA

``` r

timer$start("PERMANOVA")
z <- x |> permanova(grouping_variable = "body_site", permutation_count = 250)
timer$stop()
#> ELAPSED TIME 0.279 sec | PERMANOVA
```

Like permdisp, we could view the F-values and the null distribution of
F-values if you want to get an idea of how it looks:

``` r

data.frame(f_null = z$f_value_null_distribution) |>
  ggplot(aes(x = f_null)) +
  geom_histogram() +
  geom_vline(
    xintercept = z$f_value,
    linetype = "dashed",
    color = "#666"
  ) +
  xlab("F-value") +
  ylab("Count")
#> `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
```

![](modeling_group_differences_files/figure-html/unnamed-chunk-9-1.png)
