# Shannon diversity index

Computes the Shannon diversity index for each sample in a micropraxis
object. Shannon entropy is calculated as:

## Usage

``` r
shannon(x, log_base)

# Default S3 method
shannon(x, log_base)

# S3 method for class 'micropraxis_dataset'
shannon(x, log_base)

# S3 method for class 'micropraxis_divnet_community_estimates'
shannon(x, log_base)
```

## Arguments

- x:

  A dataset of untransformed counts, or DivNet community estimates of
  untransformed proportions.

- log_base:

  The base of the logarithm, a single finite positive number other
  than 1. Common options are `2` for bits, `10` for decimal digits, or
  `exp(1)` for nats.

## Value

A `micropraxis_alpha` object, or a `micropraxis_quantified_alpha` object
when `x` holds DivNet community estimates (see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)).
Both are lists with these fields:

- `values`:

  A numeric vector of Shannon diversity, one entry per sample, named by
  sample ID.

- `method`:

  The name of the diversity index, `"shannon"`.

A `micropraxis_quantified_alpha` object also has:

- `variances`:

  A numeric vector of the variance of each sample's diversity across the
  bootstrap replicates of the estimates, in the same order and with the
  same names as `values`.

The provenance is available with
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md).

## Details

`H = -sum(p * log(p, log_base))`

where `p` is the vector of relative abundances for a sample. Zeros are
excluded before calculation, consistent with the convention that
`0 * log(0) = 0`.

## Validation

Willis and Martin (2022) describe and evaluate DivNet's diversity
estimates, including Shannon diversity, and their bootstrap variances.
For DivNet community estimates, this function computes Shannon diversity
from the estimates and takes its variance across their bootstrap
replicates, as DivNet does.

## References

Shannon, C. E. 1948. "A Mathematical Theory of Communication." Bell
System Technical Journal 27 (4): 623–56.

Willis, Amy D., and Bryan D. Martin. 2022. “Estimating Diversity in
Networked Ecological Communities.” Biostatistics (Oxford, England) 23
(1): 207–22.
