# Reproducibility and Versioning

## What the version number promises

micropraxis version numbers are about reproducibility and breaking
changes in the API. They give you an idea of what it might cost to
update. This is the ideal we aim for; the details are below.

- If you pin a version and do not update, micropraxis should not change
  what it computes for your analyses.
- If you update, your code or results may change. That is your choice as
  a researcher, and the version number tells you whether the choice may
  require action on your part.
- We aim to say when an update could break your code. Any change that
  could alter what existing code does gets a major version bump and a
  `NEWS.md` entry saying what changed and how to migrate.

The goal is that the same version of micropraxis gives the same results
on the same machine. On other machines, operating systems, or R
versions, results should be very close, but that is best effort (see
below).

## How this differs from semantic versioning

Micropraxis uses the `MAJOR.MINOR.PATCH` format of [semantic
versioning](https://semver.org/), but it counts more things as breaking
than most packages do. In particular, **any change to results for the
same inputs and seed requires a major release**, even when it fixes a
bug or corrects a method. A bug fix that changes your numbers is
something you should decide to adopt, not something that arrives in a
patch update.

Because of this, major versions may come often. Each one only reaches
you when you update, so for a study or other long analysis, consider
pinning micropraxis to one version for its whole length (for example
with `renv`), and updating between studies, or ensuring you update all
your analysis code at once.

A major version does not mean the package is “finished” or newly hyped.
Version 1.0.0 means the public interface is defined and changes to it
are announced through the version number. A major bump only means
incompatible changes occurred, so your code or analyses may need to
change. A major version bump does not necessarily indicate major new
functionality.

## What each number means

| Update | Can your code break? | Can results change? | What to do |
|----|----|----|----|
| Major (2.0.0) | Yes | Yes | Read “Breaking changes” in `NEWS.md` before updating |
| Minor (1.3.0) | No | No | Safe. Adds features, and may add deprecation warnings |
| Patch (1.2.4) | No | No | Safe. Fixes and documentation |

Two details are worth knowing:

- A minor or patch update can turn an input that used to fail into a
  result. It should never change a result you already had.
- Raising the minimum R version is a minor change. If your R is too old,
  the install should fail rather than silently giving different results.

A result change here means a change to what micropraxis computes: an
algorithm, a default, how input is handled, or how many random numbers
are drawn. It does not include differences caused by your environment.
Different operating systems, compilers, linear algebra libraries, R
versions, and versions of the packages micropraxis builds on can produce
slightly different numbers from the same code, especially for iterative
model fits. We test on several platforms and aim to keep those
differences small, but across environments reproducibility is best
effort, not a guarantee. The last section says how to get the closest
reproduction.

## What the version number covers

The version number protects the public interface:

- Exported functions: names, arguments, argument order, defaults,
  accepted input, and the structure of what they return
- Public fields: every list element of a micropraxis object, as
  documented on the help page of the function that creates it
- Class names, as used by
  [`inherits()`](https://rdrr.io/r/base/class.html) and S3 dispatch
- Condition classes, as listed in
  [`?micropraxis_conditions`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
- Bundled datasets

It does not cover things that may change without any version increment:

- Non-exported code, and anything reached with `:::`,
  [`unclass()`](https://rdrr.io/r/base/class.html), or
  [`attr()`](https://rdrr.io/r/base/attr.html)
- The text printed by `print`, `format`, and `summary` methods, and the
  wording of messages. If your code depends on a value, get it from an
  accessor rather than parsing printed output.
- Every field of an error, warning, or message, including `message` and
  `call`. To handle a condition in code, use its class.
- Objects saved with [`saveRDS()`](https://rdrr.io/r/base/readRDS.html)
  and loaded under a different major version, including what
  [`read_provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/read_provenance.md)
  returns for them

## Working with micropraxis objects

Read results through their documented fields with `$` or `[[`, or
through accessor functions such as
[`sample_ids()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_ids.md)
and
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md)
for information that is not stored as a field. Each function’s help page
lists the fields of the object it returns. Use field names rather than
positions, since positions change when fields are added. Don’t edit
objects in place: micropraxis functions check their inputs and may
reject an edited object. Create a new object with micropraxis functions
instead.

## Saved objects

Objects saved with [`saveRDS()`](https://rdrr.io/r/base/readRDS.html)
and loaded with [`readRDS()`](https://rdrr.io/r/base/readRDS.html) keep
working as long as you stay on the same major version of micropraxis.
Each object records the major version that created it, and every
micropraxis function but one checks it, including printing and
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md).
Given an object from a different major version, older or newer, a
function stops with an error naming both versions.

To use such an object, either rerun the code that created it with the
micropraxis you have installed, or install the latest release of the
major version that created it. Rebuilding is the supported path, so to
keep an analysis usable across major versions, save your input data and
code rather than only the objects they produce.

Refusing these objects is deliberate. A major version can change what
micropraxis computes, so continuing an analysis from an object made by
another major would mix results from two versions, and its provenance
could no longer say which version produced what. If a project saves
intermediate objects, pin the micropraxis version for the life of the
project (for example with `renv`), and update between projects rather
than in the middle of one. Or, rebuild any RDS files with the new
version.

The exception is
[`read_provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/read_provenance.md),
which shows how such an object was made: each step, the call that ran
it, and the micropraxis version that ran it. Use it to see what to
rerun. It is best effort. It warns that rerunning the steps with your
installed version may give different results, and for an object from a
major version it doesn’t know, it can only guess at the steps, or fail.

Each step of an object’s provenance also records the exact micropraxis
version that ran it. `print(provenance(x), layout = "steps")` shows
these versions, so you can check whether any step falls in a version
range listed under “Known issues in earlier versions” in `NEWS.md`.

## Reading NEWS.md

`NEWS.md` is cumulative and strives to use the same headings in every
release, in this order:

1.  Breaking changes: each entry says what changed, what old code now
    does, and how to migrate
2.  Deprecations
3.  New features
4.  Fixes
5.  Known issues in earlier versions

If you pinned a version, you never receive later fixes. The last heading
names the affected functions and version range for errors found after a
release, so check it for the version you cite.

## Function lifecycle

Exported functions without a label are stable. Only functions that are
on their way out carry a label, shown on the first line of the help
page:

- **superseded**: still sound, but a better method exists; no new
  features
- **deprecated**: warns when used, and is removed in the next major
  version
- **defunct**: removed; calling it stops with the reason and the
  replacement

When a method is superseded but sound, you get a warning in a minor
release before it is removed in the next major. When a method is
obsolete or incorrect, it can be removed (or its results changed) in the
next major without a prior warning, with the explanation in `NEWS.md`.

Methods with no basis for trusting their statistical behavior should not
be included in releases. Exported functions shouldn’t report a test
statistic, p-value, interval, or uncertainty estimate (such as a
variance or standard error) without a documented basis for trusting its
error-rate behavior. For intervals and uncertainty estimates, that
behavior is whether intervals built from them contain the true value as
often as they claim. The basis can be our own experiments, an evaluation
in the published literature, or an established implementation of the
method, which ours follows. If our own experiments show a method does
not behave as claimed, that can take precedence. Each function’s
Validation section in its help page says which basis it rests on.

## Pinning a version for a paper or analysis

Every release is a git tag with a Zenodo DOI, so a cited version stays
available. In a paper or tutorial, cite the exact version and DOI, and
show how to install it:

``` r

# Install the exact version you cite
remotes::install_github("micropraxis/micropraxis@1.0.0")

# Once micropraxis is on CRAN, the archive keeps old versions too
remotes::install_version("micropraxis", version = "1.0.0")
```

The package version alone does not pin everything that affects numbers.
Micropraxis imports only packages that ship with R, plus Rcpp, and its
compiled code is built against whichever Rcpp and RcppEigen are
installed when you install it. Packages micropraxis only suggests, such
as plotting and tidyverse packages, never affect results. To reproduce
an analysis as closely as possible, record your environment next to your
results, for example with `renv` or:

``` r

sessionInfo()
```

For the closest match, reproduce the whole environment, not just the
micropraxis version: the same R version and, ideally, the same operating
system image (for example a Docker container). Even then, expect
agreement to floating-point precision rather than bit for bit on
different hardware.
