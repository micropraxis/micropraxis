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

## Releases

Development happens on `main`, which is usually working but occasionally in flux. Tagged releases are the recommended versions for regular use and reproducible work.

See `vignette("reproducibility_versioning")` for what the version numbers promise and how to pin a version.

## Minimum R Version

Requires R >= 4.1 (released May 2021). This is for the pipe (`|>`) operator, and many common packages target this as well:

- ggplot2
- vegan

## Development

For contributor setup, commands, and rules, see [AGENTS.md](./AGENTS.md). For the reasoning behind past design decisions, see [ARCHITECTURE.md](./ARCHITECTURE.md).
