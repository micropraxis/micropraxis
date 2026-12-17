# Replace zeros using LinDA's imputation method

Replaces zeros in the count matrix using the imputation strategy
described by LinDA (Zhou et al., 2022). For each zero at position
\[sample, feature\], the imputed value is the sample's library size
divided by the maximum library size across all samples in which that
feature is absent. Non-zero values are left unchanged.

## Usage

``` r
replace_zeros_linda(x)

# Default S3 method
replace_zeros_linda(x)

# S3 method for class 'micropraxis_dataset'
replace_zeros_linda(x)
```

## Arguments

- x:

  A micropraxis dataset of untransformed counts that contains at least
  one zero.

## Value

The input dataset with zeros replaced in the count matrix and a
`"replace_zeros_linda"` step added to its provenance.

## Details

For a feature, the replacement value is scaled relative to the largest
library size among samples in which that feature is absent. This yields
small positive values that vary by library size.

In this strategy, zeros are assumed to be left-censored missing data.
That is, the zero values are present because they fall below a specific
measurement threshold.

The goal is to reduce false positives in LinDA when library size is
correlated with the covariate of interest. In the LinDA paper, the
authors show that pseudocount works well except in their scenario in
which library size differed between groups by 10-fold. However, it was
found to be slightly less powerful than pseudocount when library size
was not correlated with the covariate of interest.

## References

Zhou, Huijuan, Kejun He, Jun Chen, and Xianyang Zhang. 2022. "LinDA:
Linear Models for Differential Abundance Analysis of Microbiome
Compositional Data." Genome Biology 23 (1): 95.
