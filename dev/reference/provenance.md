# Extract provenance metadata

Extract provenance metadata

## Usage

``` r
provenance(x)

# Default S3 method
provenance(x)

# S3 method for class 'micropraxis_dataset'
provenance(x)

# S3 method for class 'micropraxis_community_estimates'
provenance(x)

# S3 method for class 'micropraxis_alpha'
provenance(x)

# S3 method for class 'micropraxis_pca'
provenance(x)

# S3 method for class 'micropraxis_linda'
provenance(x)

# S3 method for class 'micropraxis_dissimilarity'
provenance(x)

# S3 method for class 'micropraxis_quantified_dissimilarity'
provenance(x)

# S3 method for class 'micropraxis_permanova'
provenance(x)

# S3 method for class 'micropraxis_permdisp'
provenance(x)

# S3 method for class 'micropraxis_proportionality'
provenance(x)
```

## Arguments

- x:

  An object from which to extract provenance.

## Value

A `micropraxis_provenance` object (see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)):
an unnamed list with one element per step that made `x`, in the order
the steps ran, starting with
[`micropraxis()`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis.md).
Each step is a list with these fields:

- `step`:

  The name of the function that ran the step, a single string, such as
  `"clr"`.

- `arguments`:

  A named list of the evaluated arguments of the step, other than the
  object it was applied to.

- `call`:

  The call that ran the step, as an unevaluated call.

- `version`:

  The full version of micropraxis that ran the step, a single string,
  such as `"1.0.0"`.
