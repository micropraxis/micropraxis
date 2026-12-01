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

For code style, testing conventions, git hygiene, and other contribution rules, see [AGENTS.md](./AGENTS.md). For the reasoning behind past design decisions, see [ARCHITECTURE.md](./ARCHITECTURE.md). The rest of this section is setup and operational notes.

### Formatting

R code is formatted with [Air](https://posit-dev.github.io/air/). Run `just format` to format everything. Run `just setup_git_hooks` (or `just setup_dev`) once to enable a pre-commit hook that rejects commits whose staged R files are not formatted. Pull requests and pushes to `main`, `staging`, and `full-check` run the same check in CI.

### Citations

Provenance cites the methods behind each step. `citations/` holds one BibTeX file per provenance step, named after the step (`citations/linda.bib` for the `linda` step), with one or more entries for the works that step cites. A step without a file prints no citations. After adding, removing, or editing a file, re-run `just generate_citations_data` to regenerate `R/sysdata.rda`.

### Vendored Code

Last update of linda, winsorize, and other MicrobiomeStat functions was against commit 11fb6e01f271c11bd8f6f1a97ad5a13908ab19a0, which was from Jun 6, 2026.

### Parallel Tests

We have parallel tests enabled (see the DESCRIPTION file). If you want to control the number of CPUs, edit your `~/.Renviron` with something like `TESTTHAT_CPUS=4`.

If you're using the justfile, then do `TESTTHAT_CPUS=4 just test_O2_debug_native`, etc.

### Test Everything

If you need to be extra thorough and want to test everything:

```
just document

just test_O2_debug_native_clean_and_recompile

just clean_test_cpp_builds
just test_cpp

just check
```
