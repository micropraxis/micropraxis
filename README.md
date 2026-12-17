# micropraxis

<!-- badges: start -->

[![R-CMD-check](https://github.com/micropraxis/micropraxis/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/micropraxis/micropraxis/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/micropraxis/micropraxis/graph/badge.svg)](https://app.codecov.io/gh/micropraxis/micropraxis)

<!-- badges: end -->

Opinionated, composable building blocks for microbiome count data analysis. A deliberately small set of validated methods covers each step, and the package keeps track of the analysis state so it can refuse invalid operations. Every result records how it was produced, including the methods' citations, so analyses can be reported and reproduced. Dependencies are kept to a minimum.

## Installation

Install a tagged release from GitHub (micropraxis contains C++ code, so you need a working compiler toolchain):

```r
# install.packages("remotes")

# Once 1.0.0 is tagged:
# remotes::install_github("micropraxis/micropraxis@1.0.0")

# For now:
remotes::install_github("micropraxis/micropraxis")
```

Besides R itself and the packages that ship with it, micropraxis needs only Rcpp, plus RcppEigen while it compiles.

## Documentation

The documentation, including the function reference and articles that walk through each analysis step, is at <https://micropraxis.github.io/micropraxis/> and covers the latest tagged release. Documentation for the development version on `main` is at <https://micropraxis.github.io/micropraxis/dev/>. (Until the first release is tagged, only the development documentation exists.)

The articles are also available offline as vignettes, but they are not built by the install above. They use ggplot2 for their plots, so building them needs ggplot2, knitr, and rmarkdown, none of which micropraxis itself uses. `dependencies = TRUE` installs them, along with testthat for the package's tests. To build and browse them:

```r
remotes::install_github(
  "micropraxis/micropraxis",
  dependencies = TRUE,
  build_vignettes = TRUE
)

browseVignettes("micropraxis")
```

## Releases

Development happens on `main`, which is usually working but occasionally in flux. Tagged releases are the recommended versions for regular use and reproducible work.

See the [Reproducibility and Versioning article](https://micropraxis.github.io/micropraxis/articles/reproducibility_versioning.html) for what the version numbers promise and how to pin a version.

## Minimum R Version

Requires R >= 4.1 (released May 2021). This is for the pipe (`|>`) operator, and many common packages target this as well:

- ggplot2
- vegan

## Development

For contributor setup, commands, and rules, see [AGENTS.md](https://github.com/micropraxis/micropraxis/blob/main/AGENTS.md). For the reasoning behind past design decisions, see [ARCHITECTURE.md](https://github.com/micropraxis/micropraxis/blob/main/ARCHITECTURE.md).
