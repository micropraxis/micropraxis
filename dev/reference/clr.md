# CLR transform

Applies the centered log-ratio (CLR) transform to the data. Each sample
is transformed by subtracting the mean of the log-transformed values
from each individual log-transformed value:

## Usage

``` r
clr(x, log_base)

# Default S3 method
clr(x, log_base)

# S3 method for class 'micropraxis_dataset'
clr(x, log_base)

# S3 method for class 'micropraxis_community_estimates'
clr(x, log_base)
```

## Arguments

- x:

  A dataset of untransformed counts, or community estimates of
  untransformed proportions, with no zeros in the data.

- log_base:

  The base of the logarithm, a finite numeric scalar greater than zero
  and unequal to one. The same base is used for the point estimate and
  every replicate, when replicates are present. Common choices are `2`,
  `exp(1)`, and `10`.

## Value

An object of the same class as `x`, holding CLR-transformed values. Its
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md)
records `log_base`. For a dataset, the CLR-transformed counts replace
the `counts` field, which keeps its name. For community estimates,
`community_estimate` and each of `replicates` are transformed.

## Details

`clr(x) = log(x, log_base) - mean(log(x, log_base))`

See
<https://en.wikipedia.org/wiki/Compositional_data#Center_log_ratio_transform>.

The data object must contain no zeros before calling this function. If
zeros are present, use
[`replace_zeros_constant()`](https://micropraxis.github.io/micropraxis/dev/reference/replace_zeros_constant.md)
or an equivalent before calling `clr()`.
