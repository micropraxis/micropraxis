# Provenance

``` r

library(micropraxis)
```

## Basics

First, let’s do a tiny little analysis pipeline:

``` r

result <- micropraxis(
  counts = moving_pictures$counts,
  sample_data = moving_pictures$sample_data
) |>
  replace_zeros_constant(zero_replacement_value = 0.5) |>
  clr(log_base = exp(1)) |>
  permdisp(
    grouping_variable = "body_site",
    permutation_count = 10,
    ordination_maximum_dimensions = 2
  )
```

Let’s try the basic provenance printing:

``` r

provenance(result)
#> micropraxis(counts = moving_pictures$counts, sample_data = moving_pictures$sample_data) |>
#>   replace_zeros_constant(zero_replacement_value = 0.5) |>
#>   clr(log_base = exp(1)) |>
#>   permdisp(grouping_variable = "body_site", permutation_count = 10, ordination_maximum_dimensions = 2)
```

You don’t have to do anything special to get an okay looking provenance
chain since there is a printer for micropraxis `provenance` objects.

But you can see it written out using print:

``` r

result |> provenance() |> print(layout = "pipeline", argument_style = "call")
#> micropraxis(counts = moving_pictures$counts, sample_data = moving_pictures$sample_data) |>
#>   replace_zeros_constant(zero_replacement_value = 0.5) |>
#>   clr(log_base = exp(1)) |>
#>   permdisp(grouping_variable = "body_site", permutation_count = 10, ordination_maximum_dimensions = 2)
```

As you see, there are a couple of options for printing: `layout` and
`argument_style`. Check out the `print.micropraxis_provenance` docs for
more info.

Let’s try one other way to show provenance. This time, we will use the
steps, and let’s try out the “full” argument style.

``` r

result |> provenance() |> print(layout = "steps", argument_style = "compact")
#> 1. micropraxis(counts = <34 x 770 matrix>, sample_data = <34 x 3 data.frame>, taxonomy = NULL, unassigned_taxonomy_labels = <character>, drop_empty_samples = FALSE, drop_empty_features = FALSE) [micropraxis 1.0.0.9000]
#> 2. replace_zeros_constant(zero_replacement_value = 0.5) [micropraxis 1.0.0.9000]
#> 3. clr(log_base = 2.71828182845905) [micropraxis 1.0.0.9000]
#>    Aitchison J (1982). "The statistical analysis of compositional data." _J. R. Stat. Soc. Series B Stat. Methodol._, *44*(2), 139-160. ISSN 1369-7412,1467-9868. doi:10.1111/j.2517-6161.1982.tb01195.x <https://doi.org/10.1111/j.2517-6161.1982.tb01195.x>.
#> 4. permdisp(grouping_variable = "body_site", permutation_count = 10, ordination_maximum_dimensions = 2) [micropraxis 1.0.0.9000]
#>    Anderson MJ (2006). "Distance-based tests for homogeneity of multivariate dispersions." _Biometrics_, *62*(1), 245-253. ISSN 0006-341X,1541-0420. doi:10.1111/j.1541-0420.2005.00440.x <https://doi.org/10.1111/j.1541-0420.2005.00440.x>.
#>    Aton M, McDonald D, Cañardo Alastuey J, Azom R, Batra P, Bezshapkin V, Bolyen E, Cagle A, Caporaso JG, Debelius JW, Gorlick K, Hamsanipally N, Hunger L, Keluskar A, Liao D, Lu YY, Navas-Molina JA, Pitman A, Rideout JR, Sazonov A, Sathappan B, Schwarzberg Lipson K, Sfiligoi I, Tapo C, Vázquez-Baeza Y, Wu Z, Xu ZZ, Ye MS, Zhao J, Knight R, Morton JT, Zhu Q (2026). "Scikit-bio: a fundamental Python library for biological omic data analysis." _Nat. Methods_, *23*(2), 274-276. ISSN 1548-7091,1548-7105. doi:10.1038/s41592-025-02981-z <https://doi.org/10.1038/s41592-025-02981-z>.
```

This time, you can see a step-by-step procedure. It uses a bit different
format for the arguments, so that you can get an idea for what the “big”
arguments like matrices and data frames were like in terms of there
shapes. Also, it shows any relevant citations for each step of the
pipeline, and the version of micropraxis that ran each step.

*Note: the “steps” style output is a little messy at the moment. But we
will clean it up soon!*

## Step-by-Step

Every artifact created by a public-facing micropraxis function knows
about its provenance. Let’s go step-by-step through that last example,
showing the provenance at each step.

``` r

x <- micropraxis(
  counts = moving_pictures$counts,
  sample_data = moving_pictures$sample_data
)
provenance(x)
#> micropraxis(counts = moving_pictures$counts, sample_data = moving_pictures$sample_data)
```

``` r

x <- replace_zeros_constant(x, zero_replacement_value = 0.5)
provenance(x)
#> micropraxis(counts = moving_pictures$counts, sample_data = moving_pictures$sample_data) |>
#>   replace_zeros_constant(zero_replacement_value = 0.5)
```

``` r

x <- clr(x, log_base = exp(1))
provenance(x)
#> micropraxis(counts = moving_pictures$counts, sample_data = moving_pictures$sample_data) |>
#>   replace_zeros_constant(zero_replacement_value = 0.5) |>
#>   clr(log_base = exp(1))
```

``` r

x <- permdisp(
  x,
  grouping_variable = "body_site",
  permutation_count = 10,
  ordination_maximum_dimensions = 2
)
provenance(x)
#> micropraxis(counts = moving_pictures$counts, sample_data = moving_pictures$sample_data) |>
#>   replace_zeros_constant(zero_replacement_value = 0.5) |>
#>   clr(log_base = exp(1)) |>
#>   permdisp(grouping_variable = "body_site", permutation_count = 10, ordination_maximum_dimensions = 2)
```

Isn’t that cool? It means that you could serialize some micropraxis
artifact with something like `saveRDS`, send it to your colleague, they
could read it with `readRDS`, and check out the provenance for
themselves. If they have a different major version of micropraxis
installed,
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md)
will refuse the object, but
[`read_provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/read_provenance.md)
can still show its steps on a best-effort basis; see the
`reproducibility_versioning` vignette.

``` r

rds_file <- "x.rds"
saveRDS(x, file = rds_file)
y <- readRDS(file = rds_file)
provenance(y)
#> micropraxis(counts = moving_pictures$counts, sample_data = moving_pictures$sample_data) |>
#>   replace_zeros_constant(zero_replacement_value = 0.5) |>
#>   clr(log_base = exp(1)) |>
#>   permdisp(grouping_variable = "body_site", permutation_count = 10, ordination_maximum_dimensions = 2)

# Remove the rds file
suppressWarnings(invisible(file.remove(rds_file)))
```
