# PCA – Principal Component Analysis

Perform principal component analysis (PCA) on centered log-ratio (CLR)
transformed data. Data are centered but not scaled, and the principal
components are computed with singular value decomposition.

## Usage

``` r
pca(x)

# Default S3 method
pca(x)

# S3 method for class 'micropraxis_dataset'
pca(x)
```

## Arguments

- x:

  An object to analyze. Must be a CLR-transformed `micropraxis_dataset`.

## Value

A `micropraxis_pca` object (see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)),
a list with these fields:

- `sample_scores`:

  A numeric matrix of principal component scores, with one row per
  sample and one column per component. Row names are the sample IDs and
  column names `pc1`, `pc2`, and so on.

- `proportion_explained`:

  A named numeric vector of the proportion of variance explained by each
  component, as described above.

The provenance is available with
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md).

## Details

The input must be CLR-transformed with
[`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md);
otherwise an error is raised.

## Proportion of variance explained

Every result carries the proportion of total variance explained by each
principal component, in the `proportion_explained` field. It is a named
numeric vector (`pc1`, `pc2`, ...) with one entry per column of the
scores. Each entry is in \[0, 1\], and the entries sum to 1 when all
components are kept.
