# Replace zeros with a constant

Replaces each zero count with `zero_replacement_value`. Nonzero counts
are left unchanged; the value is not added to them, as a pseudocount
would be.

## Usage

``` r
replace_zeros_constant(x, zero_replacement_value)

# Default S3 method
replace_zeros_constant(x, zero_replacement_value)

# S3 method for class 'micropraxis_dataset'
replace_zeros_constant(x, zero_replacement_value)
```

## Arguments

- x:

  A micropraxis dataset.

- zero_replacement_value:

  A single positive finite number with which any zeros in `counts` will
  be replaced.

## Value

The input dataset with zeros replaced in `counts` and a
`"replace_zeros_constant"` step added to its provenance.
