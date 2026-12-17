# Proportionality

Two features are proportional when their abundances rise and fall
together across samples. This vignette measures proportionality with
symmetric phi ($`\phi_s`$), uses a permutation-based false discovery
rate (FDR) to choose a cutoff, and then looks at the proportional pairs
as a heatmap and as clusters of features.

``` r

library(micropraxis)
library(ggplot2)

set.seed(39847)
```

## Picking features

Take a small sample of features, based on their size. They are already
arranged by count:

``` r

colSums(moving_pictures$counts) |> plot()
```

![](proportionality_files/figure-html/unnamed-chunk-2-1.png)

So we can take the first N that we want.

``` r

feature_count <- 100
tiny_counts <- moving_pictures$counts[, seq_len(feature_count), drop = FALSE]

clr_data <- micropraxis(
  counts = tiny_counts,
  sample_data = moving_pictures$sample_data
) |>
  replace_zeros_constant(zero_replacement_value = 0.5) |>
  clr(log_base = exp(1))
```

Taking the most abundant features is enough for this example, but in a
real analysis, filtering should take into account sample size, feature
prevalence, and total feature abundance. Abundance alone is not enough:
a feature can be very abundant but present in only a few samples. That
is too few observations to say anything about its proportionality to
other features, since most of its values are the 0.5 that replaced its
zeros.

``` r

data.frame(
  prevalence = colMeans(tiny_counts > 0),
  abundance = colSums(tiny_counts)
) |>
  ggplot(aes(x = abundance, y = prevalence)) +
  geom_point() +
  scale_x_log10() +
  geom_smooth(method = "lm", formula = y ~ x) +
  xlab("Feature Abundance") +
  ylab("Feature Prevalence")
```

![](proportionality_files/figure-html/unnamed-chunk-4-1.png)

## Computing phi_s

Takes a few seconds with the top 100 features.

``` r

phi <- clr_data |>
  symmetric_phi(
    cutoffs = seq(from = 0.01, to = 1, by = 0.01),
    permutation_count = 250,
    target_false_discovery_rate = 0.05
  )

phi$values[1:5, 1:5] |> round(digits = 2)
#>                                  4b5eeb300368260019c1fbc7a3c718fc
#> 4b5eeb300368260019c1fbc7a3c718fc                             0.00
#> fe30ff0f71a38a39cf1717ec2be3a2fc                             1.91
#> d29fe3c70564fc0f69f2c03e0d1e5561                             2.78
#> 868528ca947bc57b69ffdf83e6b73bae                             2.03
#> 154709e160e8cada6bfb21115acc80f5                             0.35
#>                                  fe30ff0f71a38a39cf1717ec2be3a2fc
#> 4b5eeb300368260019c1fbc7a3c718fc                             1.91
#> fe30ff0f71a38a39cf1717ec2be3a2fc                             0.00
#> d29fe3c70564fc0f69f2c03e0d1e5561                             0.30
#> 868528ca947bc57b69ffdf83e6b73bae                             1.80
#> 154709e160e8cada6bfb21115acc80f5                             3.05
#>                                  d29fe3c70564fc0f69f2c03e0d1e5561
#> 4b5eeb300368260019c1fbc7a3c718fc                             2.78
#> fe30ff0f71a38a39cf1717ec2be3a2fc                             0.30
#> d29fe3c70564fc0f69f2c03e0d1e5561                             0.00
#> 868528ca947bc57b69ffdf83e6b73bae                             3.34
#> 154709e160e8cada6bfb21115acc80f5                            24.21
#>                                  868528ca947bc57b69ffdf83e6b73bae
#> 4b5eeb300368260019c1fbc7a3c718fc                             2.03
#> fe30ff0f71a38a39cf1717ec2be3a2fc                             1.80
#> d29fe3c70564fc0f69f2c03e0d1e5561                             3.34
#> 868528ca947bc57b69ffdf83e6b73bae                             0.00
#> 154709e160e8cada6bfb21115acc80f5                             0.31
#>                                  154709e160e8cada6bfb21115acc80f5
#> 4b5eeb300368260019c1fbc7a3c718fc                             0.35
#> fe30ff0f71a38a39cf1717ec2be3a2fc                             3.05
#> d29fe3c70564fc0f69f2c03e0d1e5561                            24.21
#> 868528ca947bc57b69ffdf83e6b73bae                             0.31
#> 154709e160e8cada6bfb21115acc80f5                             0.00
phi$false_discovery_rates |> head()
#>   cutoff false_discovery_rate
#> 1   0.01         0.000000e+00
#> 2   0.02         0.000000e+00
#> 3   0.03         0.000000e+00
#> 4   0.04         0.000000e+00
#> 5   0.05         0.000000e+00
#> 6   0.06         7.407407e-05
phi$cutoff
#> [1] 0.37
```

``` r

phi$false_discovery_rates |>
  ggplot(aes(x = cutoff, y = false_discovery_rate)) +
  geom_path() +
  xlab(expression(phi[s])) +
  ylab("False Discovery Rate")
```

![](proportionality_files/figure-html/unnamed-chunk-6-1.png)

A pair counts as a discovery at a cutoff when its $`\phi_s`$ is strictly
less than the cutoff, so the discoveries at the chosen cutoff are the
pairs with `phi$values < phi$cutoff`.

The `values` matrix lists each pair twice (A-B and B-A). For plotting,
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) gives one
row per pair instead, with a `discovery` column marking the pairs below
the chosen cutoff:

``` r

phi_pairs <- as.data.frame(phi)
head(phi_pairs)
#>                       feature_id_1                     feature_id_2
#> 1 4b5eeb300368260019c1fbc7a3c718fc fe30ff0f71a38a39cf1717ec2be3a2fc
#> 2 4b5eeb300368260019c1fbc7a3c718fc d29fe3c70564fc0f69f2c03e0d1e5561
#> 3 4b5eeb300368260019c1fbc7a3c718fc 868528ca947bc57b69ffdf83e6b73bae
#> 4 4b5eeb300368260019c1fbc7a3c718fc 154709e160e8cada6bfb21115acc80f5
#> 5 4b5eeb300368260019c1fbc7a3c718fc 1d2e5f3444ca750c85302ceee2473331
#> 6 4b5eeb300368260019c1fbc7a3c718fc 0305a4993ecf2d8ef4149fdfc7592603
#>          method     value discovery
#> 1 symmetric_phi 1.9088740     FALSE
#> 2 symmetric_phi 2.7814700     FALSE
#> 3 symmetric_phi 2.0347891     FALSE
#> 4 symmetric_phi 0.3476438      TRUE
#> 5 symmetric_phi 2.0881590     FALSE
#> 6 symmetric_phi 0.4074730     FALSE
```

Look at all the $`\phi_s`$ values, one point per pair, with the chosen
cutoff as a dashed line:

``` r

phi_pairs |>
  transform(pair = paste(feature_id_1, feature_id_2, sep = "_")) |>
  ggplot(aes(x = value, y = reorder(pair, -value), color = discovery)) +
  geom_point(size = 1) +
  geom_vline(xintercept = phi$cutoff, linetype = "dashed") +
  scale_x_log10() +
  theme_classic() +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank()) +
  ylab("Feature Pair") +
  xlab(expression(phi[s]))
```

![](proportionality_files/figure-html/unnamed-chunk-8-1.png)

## A clustered heatmap

We could make dendrograms too. The heatmap clusters features by how
similar their rows of $`\phi_s`$ values are, so features that are
proportional to the same other features end up together. We would like
to “zero out” any $`\phi_s`$ values that are above the FDR cutoff, so
that every pair that isn’t a discovery looks the same rather than adding
noise. The natural choice would be Infinity, since larger $`\phi_s`$
means less proportional, but that will break all clustering algorithms.
We can get pretty much the same effect by setting any $`\phi_s`$ over
the cutoff to some “big” number. You can play with it, but generally
anything from the max observed $`\phi_s`$ value and higher will give
pretty much the same dendrograms.

``` r

# Degenerate pairs have infinite phi_s, so base the fill value on the finite
# ones
fill_value <- max(phi$values[is.finite(phi$values)]) * 10
max_proportional_phi <- max(phi_pairs$value[phi_pairs$discovery])

phi_for_clustering <- phi$values
phi_for_clustering[phi_for_clustering >= phi$cutoff] <- fill_value

# Phi values below the cutoff run from black (0) to light grey (the largest
# one), and the fill values above the cutoff are white.
below_cutoff_colors <- colorRampPalette(
  colors = c("#000000", "#DDDDDD"),
  space = "Lab"
)(99)

heatmap(
  x = phi_for_clustering,
  col = c(below_cutoff_colors, "#FFFFFF"),
  breaks = c(
    seq(from = 0, to = max_proportional_phi, length.out = 100),
    fill_value
  ),
  # Don't scale the color palette
  scale = "none",
  symm = TRUE,
  hclustfun = \(d) hclust(d, method = "complete"),
  labRow = NA,
  labCol = NA,
  # No labels, so no room is needed for them
  margins = c(1, 1)
)
```

![](proportionality_files/figure-html/unnamed-chunk-9-1.png)

## Plotting features by cluster

Another fun thing to do is to plot the CLR values of the proportional
features across the samples. Rather than let every feature sit in the
same panel, we can group them into clusters: two features are in the
same cluster when a chain of proportional pairs links them, even if they
are not proportional to each other directly. These are the connected
components of the network whose edges are the proportional pairs, and
you can find them without a network package. Single-linkage clustering
joins two groups at the smallest $`\phi_s`$ between them, so cutting its
dendrogram at the FDR cutoff gives exactly these clusters. Features with
no proportional partner end up alone in their own cluster, so we drop
those.

``` r

# Single linkage needs finite distances, and phi_for_clustering already has
# every pair at or above the cutoff (including infinite ones) set to the fill
# value, which leaves the clusters unchanged
single_linkage <- hclust(as.dist(phi_for_clustering), method = "single")
cluster_membership <- cutree(single_linkage, h = phi$cutoff)
cluster_sizes <- table(cluster_membership)
cluster_membership <- cluster_membership[
  cluster_membership %in% names(cluster_sizes)[cluster_sizes > 1]
]
# Renumber the remaining clusters 1, 2, ... for the facet labels
cluster_membership[] <- match(cluster_membership, unique(cluster_membership))

# One row per sample and feature. as.vector() reads the matrix column by
# column, so the samples repeat within each feature.
clr_values <- clr_data$counts
clr_long <- data.frame(
  sample = rep(rownames(clr_values), times = ncol(clr_values)),
  feature = rep(colnames(clr_values), each = nrow(clr_values)),
  clr = as.vector(clr_values)
)
clr_long <- clr_long[
  clr_long$feature %in% names(cluster_membership),
  ,
  drop = FALSE
]
clr_long$cluster <- factor(cluster_membership[clr_long$feature])
clr_long$body_site <- clr_data$sample_data[clr_long$sample, "body_site"]

clr_long |>
  ggplot(aes(x = sample, y = clr, group = feature, color = body_site)) +
  facet_wrap(~cluster) +
  geom_path() +
  xlab("Sample") +
  ylab("CLR") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, size = 6))
```

![](proportionality_files/figure-html/unnamed-chunk-10-1.png)
