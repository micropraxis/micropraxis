# Read the provenance of an object from any version of micropraxis

Reads the provenance of a micropraxis object, even one created by a
different major version of micropraxis, so you can see how it was made
and rerun those steps with the version you have installed. Every other
micropraxis function, including
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md),
refuses objects from a different major version.

Reading across major versions is best effort. When the object comes from
a different major version, `read_provenance()` warns, and rerunning its
steps with the installed version may give different results, since a
major version can change what micropraxis computes. When the installed
version doesn't know how that major version stores provenance, it makes
a best guess, and when even that fails, it stops with a
`micropraxis_version_error`.

Unlike the rest of the package, `read_provenance()` is not covered by
the compatibility rules for saved objects (see
[`vignette("reproducibility_versioning")`](https://micropraxis.github.io/micropraxis/dev/articles/reproducibility_versioning.md)).

## Usage

``` r
read_provenance(x)

# Default S3 method
read_provenance(x)
```

## Arguments

- x:

  A micropraxis object with provenance, such as a dataset or a result,
  or a provenance object.

## Value

A data frame with one row per step, in the order the steps ran, and the
character columns:

- `step`: the name of the function that ran the step.

- `call`: the call as written, with the object it was applied to left
  out for every step but the first, as in a `|>` pipeline.

- `version`: the micropraxis version that ran the step, or `NA` for
  objects created before versions were recorded.

## See also

[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md)
to get the provenance of an object from the installed major version.

## Examples

``` r
x <- micropraxis(counts = moving_pictures$counts) |>
  select_features(keep = 1:5)

read_provenance(x)
#>              step                                         call    version
#> 1     micropraxis micropraxis(counts = moving_pictures$counts) 1.0.0.9000
#> 2 select_features                  select_features(keep = 1:5) 1.0.0.9000
```
