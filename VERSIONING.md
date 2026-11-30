# Versioning and Releases

These are the guidelines for how micropraxis is versioned and released. It
applies to every contributor, human or AI. The user-facing explanation is the
`reproducibility_versioning` vignette, and the reasoning behind these rules is
in [ARCHITECTURE.md](./ARCHITECTURE.md). Code style, testing, and git rules are
in [AGENTS.md](./AGENTS.md).

(These are the goals we're striving for, at least!)

## Principle

A version number tells a researcher what updating might cost. It is about
reproducibility and API compatibility, not about marketing or quantity and
quality of features.

- Pinning a version should keep working: if you do not update micropraxis,
  nothing it computes should change.
- Updating may break code or change results, and the version number says whether
  it can. Any change that could alter what existing code does is a major bump
  with a `NEWS.md` entry saying what changed and how to migrate.
- A release's version is set by the highest-severity change since the previous
  release, never by how big the release feels. When a release mixes changes, the
  highest row in the table below wins. When in doubt, treat a change as
  breaking.

The format is semantic versioning (`MAJOR.MINOR.PATCH`), but "breaking" is
defined more strictly than usual: see the table.

Between releases the development version carries a `.9000` suffix (for
example `1.2.3.9000`).

## Before 1.0.0

There is no `0.y.z` phase. The repository stays at `0.0.0.9000` while private
and has no compatibility guarantees. When it goes public it moves to
`1.0.0.9000`, and `1.0.0` is released soon after, before any manuscript
submission. From `1.0.0` every rule in this document applies.

Everything exported at `1.0.0` is a commitment: removing it afterward requires a
major bump. Before tagging `1.0.0`, review the exported surface against the
promotion criteria below, and move anything that does not meet them to an
experimental branch (see below).

## Version Bump Table

Examples of changes and what type of version bump they require.

| Change                                                                                                                                   | Bump                                                  |
| ---------------------------------------------------------------------------------------------------------------------------------------- | ----------------------------------------------------- |
| Docs, tests, internal refactor, speedup with unchanged results (up to floating-point noise)                                              | Patch                                                 |
| Fix for input that previously errored or crashed (it now returns a result)                                                               | Patch                                                 |
| Wording of messages, or text from `print`, `format`, `summary` methods                                                                   | Patch                                                 |
| Adding, removing, or silencing a warning or message (turning a warning into an error is Major, below)                                    | Patch                                                 |
| New exported function, new method, or new optional argument whose default preserves old behavior                                         | Minor                                                 |
| New public field on a returned object                                                                                                    | Minor (Major if the field set is documented as fixed) |
| Deprecating a function or argument (old code still runs, now with a warning)                                                             | Minor                                                 |
| Raising the minimum R version                                                                                                            | Minor                                                 |
| Removing or renaming an exported function, argument, class, or public field                                                              | Major                                                 |
| Reordering positional arguments                                                                                                          | Major                                                 |
| Changing a default value, even from 0.2 to 0.22                                                                                          | Major                                                 |
| Narrowing accepted input, or turning a warning into an error                                                                             | Major                                                 |
| Retyping a public field                                                                                                                  | Major                                                 |
| Changing the structure of a return value: class, field or column names, order, dimensions, types                                         | Major                                                 |
| Any change to what micropraxis computes (results for the same inputs, seed, and environment), including bug fixes and method corrections | Major                                                 |
| Changing how many random numbers a function draws, or in what order                                                                      | Major                                                 |
| Changing values in a bundled dataset                                                                                                     | Major                                                 |
| Removing an obsolete or incorrect method                                                                                                 | Major                                                 |

Notes:

- **Result changes are about our code, not the environment.** A result change
  is a change to what micropraxis computes: an algorithm, a default, input
  handling, or random-number use. Differences that come from the environment
  (the OS, compiler, BLAS/LAPACK, the R version, or the versions of mgcv, nlme,
  Rcpp, or RcppEigen) are not result changes, and neither is floating-point
  noise from reordering operations in a computation that is mathematically the
  same. Across environments, reproducibility is best effort: we do not promise
  bitwise or fixed-tolerance agreement, because compiled code and iterative fits
  give slightly different numbers on different machines and CI platforms.
- **Intent decides, tolerance is the backstop.** Structure (classes, names,
  dimensions, types) and the number and order of random draws are exact,
  because our code determines them. Numerical output is compared at the
  tolerance of the reference test that covers it. A deliberate change to what
  is computed is a major bump even when it moves results by less than that
  tolerance, since the reference tests cannot see it.
- Raising the minimum R version is minor because installation should fail
  and so no results change silently. Never do it in a patch, and change
  `Depends` in `DESCRIPTION` and the README's minimum-R section together.

## Public interface

### Covered

Changes to these follow the version bump table:

- Exported functions: names, arguments, argument order, defaults, accepted
  input, and return structure
- Public fields: every list element of a micropraxis object, documented per
  class with a name, type, shape, and meaning
- Class names, as used by `inherits()` and S3 dispatch
- Condition classes, and the extra condition fields documented in
  `?micropraxis_conditions`
- Bundled datasets

### Not covered

These may change, even incompatibly, without any version increment:

- Non-exported code, and anything reached with `:::`, `unclass()`, or `attr()`
- Text from `print`, `format`, and `summary` methods, and the wording of
  messages (users should use fields or accessors for anything they depend on)
- The `message`, `call`, and `context` fields of conditions, which describe
  the problem for a reader rather than for code (handle conditions by class
  and the other documented fields)
- Serialized objects (`saveRDS()`) loaded across major versions, including
  what `read_provenance()` returns for them
- Modifying an object in place, for example with `$<-`, `[[<-`, or `attr<-`;
  micropraxis functions may reject an edited object

### Public fields and internal data

- Every list element of a micropraxis object is a public field. Read fields
  by name with `$` or `[[`. Each class documents its fields on the help page
  of the function that creates it.
- Internal data is stored in attributes whose names start with
  `micropraxis_`. Attributes are not covered.
- A field has no accessor function. Exported accessors exist only to read
  internal data (`sample_ids()`, `provenance()`) or to compute a value
  (`sample_count()`).
- Adding a public field is minor. Removing, renaming, or retyping one is
  major, and so is moving a field's data into an attribute.
- Each class has a test that pins its field names.
- Indexing by position, such as `x[[2]]`, is not covered, because positions
  change when fields are added.

### Saved objects

Each object records the major version that created it, and each step of its
provenance records the full version that ran it. Every exported function that
receives an object from a different major version, older or newer, stops with a
message naming that version and how to rebuild the object. This includes
printing and `provenance()`. Rebuilding is the correct fix.

The one exception is `read_provenance()`, which reads the provenance of an
object from any major version, so users can see how it was made before
rebuilding it. It is best effort: it warns when the object is from another
major version, may only guess at the layout of a major version it doesn't know,
and is not covered by the rules in this document.

## Deprecation and removal

Because any and all breaking changes require a major version bump, individual
major bumps should be cheap. Because of this, there is no minimum waiting
period, only an ordering rule: users see a warning before a removal whenever the
old method still gives sound results.

- **Superseded but sound.** Mark it deprecated and warn in a minor release,
  naming the replacement. Remove it in the next major.
- **Obsolete or incorrect.** Remove it, or change its results, in the next major
  with no prior deprecation. The explanation goes in `NEWS.md`.
- **Stubs.** A removed function stays as a defunct stub that stops with the
  reason and the replacement, so users see why it went instead of "could not
  find function". Stubs are kept indefinitely. A removed name may be reused
  only in a major release, with a `NEWS.md` entry.
- **Errors in earlier releases.** Users who pinned a version never see the fix.
  `NEWS.md` gets a "Known issues in earlier versions" entry naming the affected
  functions and version range.

## Lifecycle labels

An exported function without a label is stable: documented, tested, and covered
by every rule in this document. Only non-stable functions carry a label.

| Label      | Meaning                                                   |
| ---------- | --------------------------------------------------------- |
| superseded | Still sound, but a better method exists; no new features  |
| deprecated | Warns on use; removed in the next major                   |
| defunct    | Removed; a stub stops with the reason and the replacement |

A function's label goes on the first line of its help page.

## Evidence rule and experimental branches

There is no "experimental" label on exported functions. Exported means stable.
Anything unproven lives on an experimental branch named after the feature,
`experimental-<feature>` (for example `experimental-dirichlet`), never on
`main`. Code on these branches can change or be dropped freely. Once exported,
removing it is a major bump.

- Experimental code lives in its own files, named after the `main` file it
  extends: `R/experimental-<name>.R` and
  `tests/testthat/test-experimental-<name>.R` (for example, experimental `pca()`
  methods go in `R/experimental-pca.R`). Keeping it out of shared files means a
  branch can be promoted, or rebuilt on a newer `main`, by moving files.
- A branch does not have to track `main`, and may be parked indefinitely, for
  example until it is validated. To revive a parked branch, copying its
  experimental files onto the current `main` is usually easier than merging
  `main` into it.
- When code is removed from `main` to start a branch, tag the last commit that
  still has it, so that state stays findable even if the branch is rebased or
  deleted.
- Merging `main` into a branch that was split off by deleting code from `main`
  replays the deletion. Before merging anything else from `main`, record the
  deletion commits with `git merge -s ours`, or rebuild the branch by copying.

Two kinds of code belong on these branches:

- **Evidence-unproven:** there is no basis, of the kinds the evidence rule
  accepts, for trusting that the method behaves as claimed, for example that
  its error rates are controlled.
- **Interface-unsettled:** the method is sound, but arguments, defaults, or
  return shape are not yet settled.

**Evidence rule.** No exported function emits a test statistic, p-value,
interval, or uncertainty estimate (such as a variance or standard error)
without a documented basis for trusting its error-rate behavior. For intervals
and uncertainty estimates, the behavior in question is coverage: intervals
built from them contain the true value at the stated rate. Any one of these is
a basis:

- Our own experiments.
- An evaluation in the published literature.
- An established implementation of the method by a group whose work we have
  reason to trust, for example from reading its code or working with it, which
  our implementation follows.

Published work and other packages are not taken as gospel, but neither do we
re-derive every method ourselves. If our own experiments show that a method
does not behave as claimed, that evidence wins over any of the above, and the
method is treated as obsolete or incorrect (see Deprecation and removal). The
function's Validation section names its basis, including when it is an
implementation rather than an evaluation, so users can judge it for
themselves.

**Promotion to `main`.** Promoting a function moves its code from the
experimental files into their `main` counterparts (`R/experimental-pca.R` into
`R/pca.R`) and exports it as stable, which is a minor bump. Before promoting:

- Documented with examples, including the method's assumptions, and a Validation
  section citing the evidence (our own experiments, a published paper, or a
  trusted implementation, per the evidence rule)
- Unit tests for typical and edge cases, such as zeros, a single sample, and
  missing values, following the testing rules in AGENTS.md
- Results checked against a reference: an independent implementation, or a
  simulation with known truth; methods that produce p-values, intervals, or
  uncertainty estimates also need a basis for their error-rate behavior that
  meets the evidence rule
- A reference test, if the function draws random numbers or fits a model
  iteratively (see Reproducibility commitments)
- Used in at least one vignette or tutorial
- Interface reviewed: argument names (full words, per AGENTS.md), defaults,
  return structure, S3 generic and class naming, and its documented public
  fields

## Reproducibility commitments

- **Minimal dependencies.** `Imports` lists only base and recommended packages
  (currently graphics, stats, nlme, and mgcv) plus Rcpp. `LinkingTo` lists Rcpp
  and RcppEigen. Adding any other dependency needs explicit approval (see
  AGENTS.md). `Suggests` packages (plotting, tests, vignettes) must never affect
  results. Compiled code is built against whichever Rcpp and RcppEigen are
  installed at install time. Each release declares the minimum R version it was
  tested on.
- **Reference tests.** Every exported function that draws random numbers or
  fits a model iteratively has a reference test: a small input and a fixed
  seed, with the expected output written in the test, or in a snapshot when it
  is too large to write out. Outputs are compared at a relative tolerance of
  1e-6, or a looser one, with a comment saying why, where an iterative fit
  differs more across platforms. Snapshots round the output to six
  significant digits instead. To pin the number and order of random draws, the
  test also compares the next `runif(1)` after the call exactly, since R's
  default generator gives the same sequence on every platform. Deterministic
  functions need no separate reference test when their unit tests already
  check exact expected values. Changing a reference test's expected values
  requires a major bump with a `NEWS.md` entry. These tests enforce this
  policy, but they cannot see changes smaller than their tolerance (see the
  notes under the bump table).
- **Permanent releases.** Every release is a git tag (`1.2.3`) and is archived
  on Zenodo with a DOI. The CRAN archive keeps old tarballs.
- **Papers and tutorials pin the version.** They cite the exact version and DOI
  and show how to install it.

## Release checklist

1. Review the diff of the reference tests and their snapshots since the
   previous release. Any change to an expected value means a major bump. Also
   ask whether any change deliberately altered what is computed but stayed
   inside a test's tolerance; that is a major bump too.
2. Choose the bump from the highest row of the bump table that applies to any
   change since the previous release.
3. Write the `NEWS.md` entry under these headings, in this order: Breaking
   changes, Deprecations, New features, Fixes, Known issues in earlier
   versions. Each breaking entry says what changed, what old code now does,
   and how to migrate. `NEWS.md` stays cumulative.
4. Update the lifecycle label on the help page of any function whose status
   changed.
5. Check that the minimum R version in `DESCRIPTION` matches the README.
6. Run the full checks (the "Test everything" sequence in the README).
7. Set the version in `DESCRIPTION`.
8. For a major release, add the new major to `provenance_readers` and run
   `just generate_provenance_fixture`, then rerun the tests (see AGENTS.md,
   Provenance readers). The tests fail until both are done.
9. Commit, and tag `X.Y.Z` on GitHub. Archive the release on Zenodo, and copy
   the `NEWS.md` entry into the GitHub release notes.
10. Return the development version to `.9000`.

GitHub is the source of truth. CRAN asks maintainers to space submissions by
roughly one to two months, so CRAN versions may skip numbers. `NEWS.md`
describes every skipped version.
