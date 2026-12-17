# Differential Abundance/Expression

``` r

library(micropraxis)
```

## Setup Data

``` r

x <- micropraxis(
  counts = moving_pictures$counts[, 1:100],
  sample_data = moving_pictures$sample_data
)
```

## Run LinDA

LinDA accepts CLR data transformed with any valid logarithm base. It
converts CLR input to base 2 before fitting, so the results are
independent of the base used by
[`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md).
`log_fold_change`, `log_fold_change_standard_error`, and the bias
estimates are reported in log2 units.

``` r

y <- x |>
  replace_zeros_linda() |>
  clr(log_base = 2) |>
  linda(
    fixed_effects = ~ body_site + days_since_experiment_start,
    random_effects = ~ 1 | subject,
    p_adjustment_method = "BH"
  )
lapply(y$differential_abundance, head)
#> $body_siteLeftPalm
#>                                    base_mean log_fold_change
#> 4b5eeb300368260019c1fbc7a3c718fc  17689.4931       -4.992829
#> fe30ff0f71a38a39cf1717ec2be3a2fc    501.7725        3.432468
#> d29fe3c70564fc0f69f2c03e0d1e5561    405.5847        7.393805
#> 868528ca947bc57b69ffdf83e6b73bae  16221.9741       -6.708947
#> 154709e160e8cada6bfb21115acc80f5 266495.0797      -10.310885
#> 1d2e5f3444ca750c85302ceee2473331    544.5323        3.107716
#>                                  log_fold_change_standard_error statistic
#> 4b5eeb300368260019c1fbc7a3c718fc                      1.6792311 -2.973283
#> fe30ff0f71a38a39cf1717ec2be3a2fc                      1.7074072  2.010340
#> d29fe3c70564fc0f69f2c03e0d1e5561                      0.7714404  9.584415
#> 868528ca947bc57b69ffdf83e6b73bae                      1.8725754 -3.582738
#> 154709e160e8cada6bfb21115acc80f5                      1.3243763 -7.785465
#> 1d2e5f3444ca750c85302ceee2473331                      1.2652790  2.456151
#>                                       p_value adjusted_p_value
#> 4b5eeb300368260019c1fbc7a3c718fc 6.000586e-03     1.363770e-02
#> fe30ff0f71a38a39cf1717ec2be3a2fc 5.411678e-02     9.494172e-02
#> d29fe3c70564fc0f69f2c03e0d1e5561 2.435936e-10     4.059893e-09
#> 868528ca947bc57b69ffdf83e6b73bae 1.270413e-03     3.257469e-03
#> 154709e160e8cada6bfb21115acc80f5 1.760771e-08     1.291895e-07
#> 1d2e5f3444ca750c85302ceee2473331 2.050740e-02     4.185184e-02
#>                                  degrees_of_freedom
#> 4b5eeb300368260019c1fbc7a3c718fc                 28
#> fe30ff0f71a38a39cf1717ec2be3a2fc                 28
#> d29fe3c70564fc0f69f2c03e0d1e5561                 28
#> 868528ca947bc57b69ffdf83e6b73bae                 28
#> 154709e160e8cada6bfb21115acc80f5                 28
#> 1d2e5f3444ca750c85302ceee2473331                 28
#> 
#> $body_siteRightPalm
#>                                    base_mean log_fold_change
#> 4b5eeb300368260019c1fbc7a3c718fc  17689.4931       -4.415566
#> fe30ff0f71a38a39cf1717ec2be3a2fc    501.7725        2.417283
#> d29fe3c70564fc0f69f2c03e0d1e5561    405.5847        5.994625
#> 868528ca947bc57b69ffdf83e6b73bae  16221.9741       -5.080866
#> 154709e160e8cada6bfb21115acc80f5 266495.0797       -9.020374
#> 1d2e5f3444ca750c85302ceee2473331    544.5323        2.258100
#>                                  log_fold_change_standard_error statistic
#> 4b5eeb300368260019c1fbc7a3c718fc                      1.6228529 -2.720867
#> fe30ff0f71a38a39cf1717ec2be3a2fc                      1.6500726  1.464956
#> d29fe3c70564fc0f69f2c03e0d1e5561                      0.7450623  8.045804
#> 868528ca947bc57b69ffdf83e6b73bae                      1.8096031 -2.807724
#> 154709e160e8cada6bfb21115acc80f5                      1.2790915 -7.052173
#> 1d2e5f3444ca750c85302ceee2473331                      1.2224224  1.847234
#>                                       p_value adjusted_p_value
#> 4b5eeb300368260019c1fbc7a3c718fc 1.106576e-02     2.698966e-02
#> fe30ff0f71a38a39cf1717ec2be3a2fc 1.540723e-01     2.611395e-01
#> d29fe3c70564fc0f69f2c03e0d1e5561 9.231570e-09     1.025730e-07
#> 868528ca947bc57b69ffdf83e6b73bae 8.986275e-03     2.304173e-02
#> 154709e160e8cada6bfb21115acc80f5 1.135972e-07     7.099826e-07
#> 1d2e5f3444ca750c85302ceee2473331 7.530558e-02     1.479261e-01
#>                                  degrees_of_freedom
#> 4b5eeb300368260019c1fbc7a3c718fc                 28
#> fe30ff0f71a38a39cf1717ec2be3a2fc                 28
#> d29fe3c70564fc0f69f2c03e0d1e5561                 28
#> 868528ca947bc57b69ffdf83e6b73bae                 28
#> 154709e160e8cada6bfb21115acc80f5                 28
#> 1d2e5f3444ca750c85302ceee2473331                 28
#> 
#> $body_siteTongue
#>                                    base_mean log_fold_change
#> 4b5eeb300368260019c1fbc7a3c718fc  17689.4931       -5.322881
#> fe30ff0f71a38a39cf1717ec2be3a2fc    501.7725        4.739156
#> d29fe3c70564fc0f69f2c03e0d1e5561    405.5847        8.906920
#> 868528ca947bc57b69ffdf83e6b73bae  16221.9741       -3.885867
#> 154709e160e8cada6bfb21115acc80f5 266495.0797       -8.976208
#> 1d2e5f3444ca750c85302ceee2473331    544.5323        9.835898
#>                                  log_fold_change_standard_error statistic
#> 4b5eeb300368260019c1fbc7a3c718fc                      1.6228529 -3.279953
#> fe30ff0f71a38a39cf1717ec2be3a2fc                      1.6500726  2.872089
#> d29fe3c70564fc0f69f2c03e0d1e5561                      0.7450623 11.954597
#> 868528ca947bc57b69ffdf83e6b73bae                      1.8096031 -2.147359
#> 154709e160e8cada6bfb21115acc80f5                      1.2790915 -7.017643
#> 1d2e5f3444ca750c85302ceee2473331                      1.2224224  8.046235
#>                                       p_value adjusted_p_value
#> 4b5eeb300368260019c1fbc7a3c718fc 2.779128e-03     6.336178e-03
#> fe30ff0f71a38a39cf1717ec2be3a2fc 7.688775e-03     1.537755e-02
#> d29fe3c70564fc0f69f2c03e0d1e5561 1.629013e-12     1.629013e-10
#> 868528ca947bc57b69ffdf83e6b73bae 4.056660e-02     6.994242e-02
#> 154709e160e8cada6bfb21115acc80f5 1.242175e-07     6.900971e-07
#> 1d2e5f3444ca750c85302ceee2473331 9.221760e-09     9.221760e-08
#>                                  degrees_of_freedom
#> 4b5eeb300368260019c1fbc7a3c718fc                 28
#> fe30ff0f71a38a39cf1717ec2be3a2fc                 28
#> d29fe3c70564fc0f69f2c03e0d1e5561                 28
#> 868528ca947bc57b69ffdf83e6b73bae                 28
#> 154709e160e8cada6bfb21115acc80f5                 28
#> 1d2e5f3444ca750c85302ceee2473331                 28
#> 
#> $days_since_experiment_start
#>                                    base_mean log_fold_change
#> 4b5eeb300368260019c1fbc7a3c718fc  17689.4931      -1.2029863
#> fe30ff0f71a38a39cf1717ec2be3a2fc    501.7725       0.4239618
#> d29fe3c70564fc0f69f2c03e0d1e5561    405.5847       0.3533634
#> 868528ca947bc57b69ffdf83e6b73bae  16221.9741      -0.7689498
#> 154709e160e8cada6bfb21115acc80f5 266495.0797      -2.0230827
#> 1d2e5f3444ca750c85302ceee2473331    544.5323      -0.8847579
#>                                  log_fold_change_standard_error  statistic
#> 4b5eeb300368260019c1fbc7a3c718fc                      0.5851672 -2.0557994
#> fe30ff0f71a38a39cf1717ec2be3a2fc                      0.5949812  0.7125632
#> d29fe3c70564fc0f69f2c03e0d1e5561                      0.2686176  1.3154887
#> 868528ca947bc57b69ffdf83e6b73bae                      0.6524976 -1.1784715
#> 154709e160e8cada6bfb21115acc80f5                      0.4611513 -4.3870255
#> 1d2e5f3444ca750c85302ceee2473331                      0.4407515 -2.0073849
#>                                       p_value adjusted_p_value
#> 4b5eeb300368260019c1fbc7a3c718fc 0.0492334405      0.196933762
#> fe30ff0f71a38a39cf1717ec2be3a2fc 0.4820123234      0.761075544
#> d29fe3c70564fc0f69f2c03e0d1e5561 0.1990163973      0.440312087
#> 868528ca947bc57b69ffdf83e6b73bae 0.2485271378      0.492562793
#> 154709e160e8cada6bfb21115acc80f5 0.0001477453      0.005860891
#> 1d2e5f3444ca750c85302ceee2473331 0.0544484436      0.209417091
#>                                  degrees_of_freedom
#> 4b5eeb300368260019c1fbc7a3c718fc                 28
#> fe30ff0f71a38a39cf1717ec2be3a2fc                 28
#> d29fe3c70564fc0f69f2c03e0d1e5561                 28
#> 868528ca947bc57b69ffdf83e6b73bae                 28
#> 154709e160e8cada6bfb21115acc80f5                 28
#> 1d2e5f3444ca750c85302ceee2473331                 28
```

## Volcano Plot

``` r

library(ggplot2)

as.data.frame(y) |>
  ggplot(aes(x = log_fold_change, y = -log10(adjusted_p_value))) +
  geom_point(aes(color = term, shape = term), alpha = 0.5) +
  geom_hline(yintercept = -log10(0.1), linetype = "dashed", color = "#666666") +
  geom_vline(xintercept = c(-1, 1), linetype = "dashed", color = "#666666") +
  labs(
    x = expression(Log[2] ~ "Fold Change"),
    y = expression(-log[10](italic(p) * "-adj"))
  )
```

![](differential_abundance_files/figure-html/unnamed-chunk-4-1.png)
