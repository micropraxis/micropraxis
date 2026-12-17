# Aitchison distance

Computes the Aitchison distance between all pairs of samples in a
community estimates object. Aitchison distance is the Euclidean distance
in CLR-transformed space:

## Usage

``` r
aitchison_distance(x)

# Default S3 method
aitchison_distance(x)

# S3 method for class 'micropraxis_dataset'
aitchison_distance(x)

# S3 method for class 'micropraxis_divnet_community_estimates'
aitchison_distance(x)
```

## Arguments

- x:

  A CLR-transformed object, as made by
  [`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md).

## Value

A `micropraxis_dissimilarity` object, or a
`micropraxis_quantified_dissimilarity` object when `x` holds DivNet
community estimates (see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)).
Both are lists with these fields:

- `values`:

  A symmetric numeric matrix of the Aitchison distance between each pair
  of samples, with one row and one column per sample and the sample IDs
  as row and column names. The diagonal is zero.

- `method`:

  The name of the distance, `"aitchison"`.

A `micropraxis_quantified_dissimilarity` object also has:

- `variances`:

  A numeric matrix of the variance of each distance across the bootstrap
  replicates of the estimates, with the same shape and dimnames as
  `values`.

The provenance is available with
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md).

## Details

`d(x, y) = sqrt(sum((clr(x) - clr(y))^2))`

The dataset must have CLR-transformed counts applied via
[`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md)
before calling this function.

## Validation

Willis and Martin (2022) describe and evaluate DivNet's diversity
estimates and their bootstrap variances, but do not evaluate Aitchison
distance. The original DivNet implementation added Aitchison distance as
a beta diversity measure on its community estimates
(<https://github.com/adw96/DivNet/issues/27>), computed as the Euclidean
distance between CLR-transformed estimates. This function computes the
distance the same way, and takes its variance across the bootstrap
replicates of the estimates, as DivNet does for its other beta diversity
measures. The variances therefore rest on the DivNet implementation
rather than on a specific published evaluation.

## References

Willis, Amy D., and Bryan D. Martin. 2022. “Estimating Diversity in
Networked Ecological Communities.” Biostatistics (Oxford, England) 23
(1): 207–22.
