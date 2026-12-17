# Alpha Diversity

Let’s use the micropraxis package to estimate the diversity of a
microbial community.

First, load the library and set the seed for the random number
generator.

``` r

library(micropraxis)
library(ggplot2)

set.seed(7834659)
```

Define a function to calculate elapsed time. DivNet is fairly slow, but
the micropraxis implementation of it is much faster.

``` r

elapsed_time <- function(ts) {
  elapsed <- as.numeric(difftime(Sys.time(), ts, units = "secs"))
  message(sprintf("Elapsed: %.2f seconds", elapsed))
  invisible(elapsed)
}
```

Create a micropraxis dataset from the example data.

``` r

dataset <- micropraxis(
  counts = micropraxis::moving_pictures$counts[, 1:100],
  sample_data = micropraxis::moving_pictures$sample_data
)
```

## DivNet Community Estimates

Use the DivNet algorithm to generate community estimates. This will give
an estimate of the true community as well as replicates, which can be
used in downstream functions to calculate variance in diversity
measures.

*Note: We can use the “careful” settings from the original DivNet R
package since this implementation is much faster than the original.*

This should take a few moments.

``` r

ts <- Sys.time()
community_estimates <- divnet_community_estimates(
  x = dataset,
  covariates = ~body_site,
  base_feature_index = 1,
  expectation_maximization_iterations = 10,
  monte_carlo_iterations = 1000,
  step_size = 0.01,
  zero_replacement_value = 0.5,
  bootstrap_count = 5
)
#> Starting fit_aitchison...
#> EM iteration 0 of 10
#> EM iteration 1 of 10
#> EM iteration 2 of 10
#> EM iteration 3 of 10
#> EM iteration 4 of 10
#> EM iteration 5 of 10
#> EM iteration 6 of 10
#> EM iteration 7 of 10
#> EM iteration 8 of 10
#> EM iteration 9 of 10
#> Bootstrap replicate 1 of 5
#> Starting fit_aitchison...
#> EM iteration 0 of 10
#> EM iteration 1 of 10
#> EM iteration 2 of 10
#> EM iteration 3 of 10
#> EM iteration 4 of 10
#> EM iteration 5 of 10
#> EM iteration 6 of 10
#> EM iteration 7 of 10
#> EM iteration 8 of 10
#> EM iteration 9 of 10
#> Bootstrap replicate 2 of 5
#> Starting fit_aitchison...
#> EM iteration 0 of 10
#> EM iteration 1 of 10
#> EM iteration 2 of 10
#> EM iteration 3 of 10
#> EM iteration 4 of 10
#> EM iteration 5 of 10
#> EM iteration 6 of 10
#> EM iteration 7 of 10
#> EM iteration 8 of 10
#> EM iteration 9 of 10
#> Bootstrap replicate 3 of 5
#> Starting fit_aitchison...
#> EM iteration 0 of 10
#> EM iteration 1 of 10
#> EM iteration 2 of 10
#> EM iteration 3 of 10
#> EM iteration 4 of 10
#> EM iteration 5 of 10
#> EM iteration 6 of 10
#> EM iteration 7 of 10
#> EM iteration 8 of 10
#> EM iteration 9 of 10
#> Bootstrap replicate 4 of 5
#> Starting fit_aitchison...
#> EM iteration 0 of 10
#> EM iteration 1 of 10
#> EM iteration 2 of 10
#> EM iteration 3 of 10
#> EM iteration 4 of 10
#> EM iteration 5 of 10
#> EM iteration 6 of 10
#> EM iteration 7 of 10
#> EM iteration 8 of 10
#> EM iteration 9 of 10
#> Bootstrap replicate 5 of 5
#> Starting fit_aitchison...
#> EM iteration 0 of 10
#> EM iteration 1 of 10
#> EM iteration 2 of 10
#> EM iteration 3 of 10
#> EM iteration 4 of 10
#> EM iteration 5 of 10
#> EM iteration 6 of 10
#> EM iteration 7 of 10
#> EM iteration 8 of 10
#> EM iteration 9 of 10
elapsed_time(ts)
#> Elapsed: 5.71 seconds
```

*Note: If you want to suppress those log messages, you can wrap the
`divnet_community_estimates` call in `suppressMessages`. Something like
this: `suppressMessages(divnet_community_estimates(...))`.*

Finally, calculate the Shannon index of the modeled community and use
the replicates to calculate variance in those values.

``` r

shannon <- shannon(x = community_estimates, log_base = exp(1))
```

To plot it, convert the result to a data frame. Each row is one sample,
with its estimated Shannon index in `value` and the variance of that
estimate in `variance`. Draw error bars two standard deviations (the
square root of the variance) to either side of each estimate.

``` r

as.data.frame(shannon) |>
  ggplot(aes(x = sample_id, y = value)) +
  geom_point() +
  geom_segment(aes(
    y = value - 2 * sqrt(variance),
    yend = value + 2 * sqrt(variance)
  )) +
  expand_limits(y = 0) +
  labs(x = "Sample", y = "Shannon Index") +
  guides(x = guide_axis(angle = 90))
```

![](alpha_diversity_files/figure-html/plot_shannon-1.png)

See how a bunch of the samples now have the same estimate and error
bars? That’s because DivNet gives estimates for groups specified by the
`covariates` argument. In this case there are four unique sites, and so
you see four estimates for diversity.

A better visualization for this would show the estimated diversity for
only those four sites.

## Observed Counts

For comparison, you can also calculate the Shannon index directly on the
observed counts, without modeling the community first.

``` r

shannon <- shannon(x = dataset, log_base = exp(1))

as.data.frame(shannon) |>
  ggplot(aes(x = sample_id, y = value)) +
  geom_point() +
  expand_limits(y = 0) +
  labs(x = "Sample", y = "Shannon Index") +
  guides(x = guide_axis(angle = 90))
```

![](alpha_diversity_files/figure-html/unnamed-chunk-2-1.png)

Couple things to notice:

- Each sample has its own diversity estimate.
- There are no error bars. Without community estimates there are no
  replicates, so there is nothing to estimate the variance from.
- These are plug-in estimates of the observed sample, not of the true
  community, so they don’t account for unobserved taxa or for the
  across-sample information that DivNet uses.
