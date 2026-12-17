# micropraxis: Reproducible Analysis of Microbiome Data

Opinionated, composable building blocks for microbiome count data
analysis. A deliberately small set of validated methods covers each
step, and the package keeps track of the analysis state so it can refuse
invalid operations. Every result records how it was produced, including
the methods' citations, so analyses can be reported and reproduced.
Dependencies are kept to a minimum.

## Details

Start with
[`micropraxis()`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis.md),
which bundles a count table with its sample data and taxonomy into a
dataset. The package's functions take and return these objects, check
that each step suits the data's current state, and record every step in
its
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md).

Useful entry points:

- [`vignette("package_overview", package = "micropraxis")`](https://micropraxis.github.io/micropraxis/dev/articles/package_overview.md)
  for a tour of a typical analysis.

- [`vignette("reproducibility_versioning", package = "micropraxis")`](https://micropraxis.github.io/micropraxis/dev/articles/reproducibility_versioning.md)
  for what version numbers promise and how to pin a version.

- [micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  and
  [micropraxis_conditions](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
  for the classes of returned objects and of errors, warnings, and
  messages.

## See also

Useful links:

- [GitHub Repo](https://github.com/micropraxis/micropraxis)

- Please report any bugs on our [issue
  tracker](https://github.com/micropraxis/micropraxis/issues). Thanks!

## Author

**Maintainer**: Ryan Moore <moorer@udel.edu>
([ORCID](https://orcid.org/0000-0003-3337-8184))

Authors:

- Ryan Moore <moorer@udel.edu>
  ([ORCID](https://orcid.org/0000-0003-3337-8184))

- Alexa Bennett ([ORCID](https://orcid.org/0000-0002-7643-2868))
