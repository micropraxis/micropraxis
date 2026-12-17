# Beta Diversity

``` r

library(micropraxis)
library(ggplot2)
```

## Distances between samples

### Calculating Aitchison distances

Let’s start by creating a new micropraxis dataset using the included
Moving Pictures data. (This is a small subset of the real Moving
Pictures dataset: the one that is created int he QIIME tutorial.)

``` r

dataset <- micropraxis(
  counts = moving_pictures$counts,
  sample_data = moving_pictures$sample_data
)
```

Next, we will calculate the Aitchison distance between all pairs of
samples. We first need to replace zeros, CLR transform the data, and
then we can calculate the distances.

``` r

sample_distances <- dataset |>
  replace_zeros_constant(zero_replacement_value = 0.5) |>
  clr(log_base = exp(1)) |>
  aitchison_distance()

sample_distances
#> A micropraxis_dissimilarity object with fields:
#>   $values  <34 x 34 matrix>
#>   $method  "aitchison"
```

Let’s check out the distances between the first five samples:

``` r

sample_distances$values[1:5, 1:5]
#>          L1S105   L1S140   L1S208   L1S257   L1S281
#> L1S105  0.00000 36.90209 38.42028 38.95945 38.95880
#> L1S140 36.90209  0.00000 34.17494 32.46548 32.63773
#> L1S208 38.42028 34.17494  0.00000 24.25357 25.45553
#> L1S257 38.95945 32.46548 24.25357  0.00000 20.30865
#> L1S281 38.95880 32.63773 25.45553 20.30865  0.00000
```

### Heatmap

We can get a rough idea of what’s going on with a heatmap. Since our
matrix already represents a distance, we can tell `heatmap` to pass it
straight through by using `distfun = as.dist`, and also not scaling the
colors. Finally, we will show the body site and subject as color strips
on th dendrogram, to check for any patterns.

``` r

body_site_colors <- c(
  # Purple
  "Gut" = "#875692",
  # Orange
  "Tongue" = "#F38400",
  # Light Blue
  "LeftPalm" = "#A1CAF1",
  # Red
  "RightPalm" = "#BE0032"
)

subject_colors <- c(
  # Dark Blue
  "A" = "#004488",
  # Yellow
  "B" = "#DDAA33"
)

heatmap(
  x = sample_distances$values,
  symm = TRUE,
  col = hcl.colors(
    n = 100,
    palette = "YlGnBu",
    # Small distances are more yellow, large distances are more blue
    rev = TRUE
  ),
  # Don't scale the color palette
  scale = "none",
  distfun = as.dist,
  RowSideColors = body_site_colors[dataset$sample_data[
    rownames(sample_distances$values),
    "body_site"
  ]],
  ColSideColors = subject_colors[dataset$sample_data[
    rownames(sample_distances$values),
    "subject"
  ]]
)
```

![](beta_diversity_files/figure-html/unnamed-chunk-5-1.png)

### Within- vs. between-site distances

Next, let’s make those classic within- vs. between-group distance plots.

``` r

sample_distance_pairs <- as.data.frame(sample_distances)

sample_distance_pairs$body_site_1 <- dataset$sample_data[
  sample_distance_pairs$sample_id_1,
  "body_site"
]
sample_distance_pairs$body_site_2 <- dataset$sample_data[
  sample_distance_pairs$sample_id_2,
  "body_site"
]

sample_distance_pairs$within_between <- factor(
  sample_distance_pairs$body_site_1 == sample_distance_pairs$body_site_2,
  levels = c(TRUE, FALSE),
  labels = c("Same Site", "Different Site")
)

sample_distance_pairs |>
  ggplot(aes(x = within_between, y = value)) +
  geom_boxplot() +
  expand_limits(y = 0) +
  labs(x = "Body Site", y = "Aitchison Distance")
```

![](beta_diversity_files/figure-html/unnamed-chunk-6-1.png)

### Distances by body site pair

Now that we have some idea that samples from the same body site are a
bit more similar on average than samples from different body sites, we
could take a look at different pairs of body sites.

``` r

sample_distance_pairs$body_site_pair <- paste(
  pmin(sample_distance_pairs$body_site_1, sample_distance_pairs$body_site_2),
  pmax(sample_distance_pairs$body_site_1, sample_distance_pairs$body_site_2),
  sep = "-"
)

sample_distance_pairs |>
  ggplot(aes(x = body_site_pair, y = value)) +
  geom_boxplot() +
  expand_limits(y = 0) +
  facet_wrap(~within_between, scales = "free_x") +
  labs(x = "Body Site Pair", y = "Aitchison Distance") +
  guides(x = guide_axis(angle = 45))
```

![](beta_diversity_files/figure-html/unnamed-chunk-7-1.png)

### Distances over time

Let’s check out how we might look at a continuous variable. Let’s see if
there are any trends based on days since experiment start.

``` r

sample_distance_pairs$days_since_experiment_start_1 <- dataset$sample_data[
  sample_distance_pairs$sample_id_1,
  "days_since_experiment_start"
]
sample_distance_pairs$days_since_experiment_start_2 <- dataset$sample_data[
  sample_distance_pairs$sample_id_2,
  "days_since_experiment_start"
]

sample_distance_pairs$days_apart <- abs(
  sample_distance_pairs$days_since_experiment_start_1 -
    sample_distance_pairs$days_since_experiment_start_2
)

sample_distance_pairs |>
  ggplot(aes(x = days_apart, y = value)) +
  geom_point() +
  geom_boxplot(
    aes(group = as.factor(days_apart)),
    alpha = 0.5,
    outliers = FALSE
  ) +
  geom_smooth(method = "lm") +
  expand_limits(y = 0) +
  labs(x = "Days Apart", y = "Aitchison Distance")
#> `geom_smooth()` using formula = 'y ~ x'
```

![](beta_diversity_files/figure-html/unnamed-chunk-8-1.png)

Not really. Maybe we should at the same trends, but within each body
site pairing?

``` r

sample_distance_pairs |>
  ggplot(aes(x = days_apart, y = value)) +
  geom_point() +
  geom_boxplot(
    aes(group = as.factor(days_apart)),
    alpha = 0.5,
    outliers = FALSE
  ) +
  geom_smooth(method = "lm") +
  expand_limits(y = 0) +
  facet_wrap(~body_site_pair) +
  labs(x = "Days Apart", y = "Aitchison Distance")
#> `geom_smooth()` using formula = 'y ~ x'
```

![](beta_diversity_files/figure-html/unnamed-chunk-9-1.png)

Again, not too strong in terms of the trends here.

## Distances between underlying communities

Generally, we care more about measuring diversity of the underlying
communities rather than the samples themselves. We can use DivNet to do
this.

### Body site as a covariate

This time, we will use DivNet to fit a model of the community given
using body site as a covariate. Then, we calculate Aitchison distance
between the fitted community, and get variance estimates from the
bootstrap replicates of the DivNet procedure.

Normally, you would want to use higher numbers for the iterations and
bootstrap arguments, but we keep them low for the sake of the vignette.

``` r

dataset <- micropraxis(
  counts = moving_pictures$counts,
  sample_data = moving_pictures$sample_data
)

community_distances <- dataset |>
  divnet_community_estimates(
    covariates = ~body_site,
    base_feature_index = 1,
    expectation_maximization_iterations = 4,
    monte_carlo_iterations = 200,
    step_size = 0.01,
    zero_replacement_value = 0.5,
    bootstrap_count = 3
  ) |>
  clr(log_base = exp(1)) |>
  aitchison_distance()
#> Starting fit_aitchison...
#> EM iteration 0 of 4
#> EM iteration 1 of 4
#> EM iteration 2 of 4
#> EM iteration 3 of 4
#> Bootstrap replicate 1 of 3
#> Starting fit_aitchison...
#> EM iteration 0 of 4
#> EM iteration 1 of 4
#> EM iteration 2 of 4
#> EM iteration 3 of 4
#> Bootstrap replicate 2 of 3
#> Starting fit_aitchison...
#> EM iteration 0 of 4
#> EM iteration 1 of 4
#> EM iteration 2 of 4
#> EM iteration 3 of 4
#> Bootstrap replicate 3 of 3
#> Starting fit_aitchison...
#> EM iteration 0 of 4
#> EM iteration 1 of 4
#> EM iteration 2 of 4
#> EM iteration 3 of 4
```

Let’s view the result. It takes a little more care in plotting, because
DivNet gives the same estimates for samples that share the same levels
in the categorical covariate. (If we had a continuous variable, it would
need slightly different handling.)

``` r

community_distance_pairs <- as.data.frame(community_distances)

community_distance_pairs$body_site_1 <- dataset$sample_data[
  community_distance_pairs$sample_id_1,
  "body_site"
]
community_distance_pairs$body_site_2 <- dataset$sample_data[
  community_distance_pairs$sample_id_2,
  "body_site"
]

community_distance_pairs$body_site_pair <- paste(
  pmin(
    community_distance_pairs$body_site_1,
    community_distance_pairs$body_site_2
  ),
  pmax(
    community_distance_pairs$body_site_1,
    community_distance_pairs$body_site_2
  ),
  sep = "-"
)

community_distance_pairs$sample_id_1 <- NULL
community_distance_pairs$sample_id_2 <- NULL

community_distance_pairs <- unique(community_distance_pairs[
  community_distance_pairs$body_site_1 != community_distance_pairs$body_site_2,
  ,
  drop = FALSE
])

community_distance_pairs |>
  ggplot(aes(x = body_site_pair, y = value)) +
  geom_point() +
  geom_segment(aes(
    y = value - 2 * sqrt(variance),
    yend = value + 2 * sqrt(variance)
  )) +
  expand_limits(y = 0) +
  labs(x = "Body Site Pair", y = "Aitchison Distance")
```

![](beta_diversity_files/figure-html/unnamed-chunk-11-1.png)

This time, we can see some differences. Palms are more similar to each
other than to any other site, followed by palms with tongue, and finally
the pairs that include gut samples.

## Ordination

Let’s do something a bit different and plot an ordination of the sample
data.

### Principal component analysis

This time, after the CLR transform, we can use the `pca` function to run
a principal component analysis.

Just plotting plain points with no colors isn’t too informative, so
let’s join in the sample data, similar to how we did in the other
examples.

``` r

dataset <- micropraxis(
  counts = moving_pictures$counts,
  sample_data = moving_pictures$sample_data
)

sample_pca <- dataset |>
  replace_zeros_constant(zero_replacement_value = 0.5) |>
  clr(log_base = exp(1)) |>
  pca()

sample_scores <- as.data.frame(sample_pca)

sample_scores$body_site <- dataset$sample_data[
  sample_scores$sample_id,
  "body_site"
]
sample_scores$days_since_experiment_start <- dataset$sample_data[
  sample_scores$sample_id,
  "days_since_experiment_start"
]

sample_scores[c(
  "sample_id",
  "pc1",
  "pc2",
  "body_site",
  "days_since_experiment_start"
)]
#>    sample_id        pc1        pc2 body_site days_since_experiment_start
#> 1     L1S105 -20.996623  -3.541064       Gut                         140
#> 2     L1S140 -21.519731  -2.272469       Gut                           0
#> 3     L1S208 -27.391377  -1.053169       Gut                          84
#> 4     L1S257 -26.285711  -2.009478       Gut                         140
#> 5     L1S281 -26.634553  -1.901661       Gut                         168
#> 6      L1S57 -24.441376  -2.973488       Gut                          84
#> 7      L1S76 -23.294801  -3.550156       Gut                         112
#> 8       L1S8 -15.339130  -1.564550       Gut                           0
#> 9     L2S155  11.666338 -12.182537  LeftPalm                          84
#> 10    L2S175  13.829060  -8.860885  LeftPalm                         112
#> 11    L2S204   7.342699 -14.325655  LeftPalm                         140
#> 12    L2S222   9.730910 -17.752789  LeftPalm                         168
#> 13    L2S240   7.339957  15.721377  LeftPalm                           0
#> 14    L2S309   5.687822  -8.163101  LeftPalm                          84
#> 15    L2S357   9.204864  -8.302010  LeftPalm                         140
#> 16    L2S382  11.881727   5.499808  LeftPalm                         168
#> 17    L3S242  -8.578217  -1.173474 RightPalm                           0
#> 18    L3S294   4.685585  -6.992589 RightPalm                          84
#> 19    L3S313   6.289687  -5.697369 RightPalm                         112
#> 20    L3S341   4.756297  -6.873069 RightPalm                         140
#> 21    L3S360   2.949994  -8.047257 RightPalm                         168
#> 22    L3S378 -11.987599  -1.029900 RightPalm                           0
#> 23    L4S112  20.004718 -12.458524 RightPalm                         140
#> 24    L4S137  19.117311   6.516903 RightPalm                         168
#> 25     L4S63  22.308160 -20.050738 RightPalm                          84
#> 26    L5S104   4.761683  10.536793    Tongue                           0
#> 27    L5S155   3.080832  10.372523    Tongue                          84
#> 28    L5S174   3.967249  12.534854    Tongue                         112
#> 29    L5S203   5.023821  12.079544    Tongue                         140
#> 30    L5S222   4.948333  12.748688    Tongue                         168
#> 31    L5S240   4.305716  11.527693    Tongue                           0
#> 32     L6S20   6.811890  18.283952    Tongue                          84
#> 33     L6S68   7.901646  16.094645    Tongue                         140
#> 34     L6S93   8.872818  18.859155    Tongue                         168
```

### Plotting the first two components

Now we’re ready for the plot. We can include the proportion of variance
explained by the components as axis labels. Also, we will used a fixed
coordinate system of ratio 1, so we can get a better sense of the scale.

``` r

x_label <- sprintf(
  "PC1 (%.1f%%)",
  100 * sample_pca$proportion_explained[["pc1"]]
)
y_label <- sprintf(
  "PC2 (%.1f%%)",
  100 * sample_pca$proportion_explained[["pc2"]]
)

sample_scores |>
  ggplot(aes(
    x = pc1,
    y = pc2,
    shape = body_site,
    color = days_since_experiment_start
  )) +
  geom_point(alpha = 0.7, size = 3) +
  scale_color_viridis_c(end = 0.9) +
  coord_fixed() +
  labs(
    x = x_label,
    y = y_label,
    shape = "Body Site",
    color = "Day"
  )
```

![](beta_diversity_files/figure-html/unnamed-chunk-13-1.png)

Here we can see that body sites tend to group with one another.
