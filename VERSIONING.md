# Versioning and Releases

These are the guidelines we follow for versioning and releasing micropraxis.
They describe the ideal we aim for, not a contract: when a case isn't covered,
or following a rule to the letter would make no sense, use judgment and lean
toward what protects users' results. The user-facing explanation is the
`reproducibility_versioning` vignette, and the reasoning behind these
guidelines is in [ARCHITECTURE.md](./ARCHITECTURE.md). Code style, testing,
and git rules are in [AGENTS.md](./AGENTS.md).

## Principle

A version number should tell a researcher what updating might cost. It is about
reproducibility and API compatibility, not about the size or importance of
new features.

- If you don't update micropraxis, what it computes for you shouldn't change.
- If you update, your code or results may change, and the version number should
  say whether they can. A change that could alter what existing code does gets a
  major bump and a `NEWS.md` entry saying what changed and how to migrate.
- A release's version comes from its most severe change, not from how big the
  release feels. When a release mixes changes, the highest row of the table
  below wins. When in doubt, treat a change as breaking.

The format is semantic versioning (`MAJOR.MINOR.PATCH`), but "breaking" is
defined more strictly than usual: see the table. Because of that, major
versions may come often. That is expected, and it is why we suggest pinning
a version for the length of a study or analysis.

Between releases the development version carries a `.9000` suffix (for
example `1.2.3.9000`).

There are no guarantees until `1.0.0` is tagged.

### Experimental code

Exported code is stable; there is no experimental exemption. Code that isn't
ready yet lives on `experimental-<feature>` branches, in its own files (see
AGENTS.md, File Organization), until it is promoted to `main`. Promotion adds
new functions, so it is a minor bump.

## Version bump table

Examples of changes and the bump they should get.

| Change                                                                                                                                   | Bump  |
| ---------------------------------------------------------------------------------------------------------------------------------------- | ----- |
| Docs, tests, internal refactor, speedup with unchanged results (up to floating-point noise)                                              | Patch |
| Fix for input that previously errored or crashed (it now returns a result)                                                               | Patch |
| Wording of messages, or text from `print`, `format`, `summary` methods                                                                   | Patch |
| Adding, removing, or silencing a warning or message (turning a warning into an error is Major, below)                                    | Patch |
| New exported function, new method, or new optional argument whose default preserves old behavior                                         | Minor |
| New public field on a returned object                                                                                                    | Minor |
| Deprecating a function or argument (old code still runs, now with a warning)                                                             | Minor |
| Raising the minimum R version                                                                                                            | Minor |
| Removing or renaming an exported function, argument, class, or public field                                                              | Major |
| Reordering positional arguments                                                                                                          | Major |
| Changing a default value, even from 0.2 to 0.22                                                                                          | Major |
| Narrowing accepted input, or turning a warning into an error                                                                             | Major |
| Changing the type of a public field                                                                                                      | Major |
| Changing the structure of a return value: class, field or column names, order, dimensions, types                                         | Major |
| Any change to what micropraxis computes (results for the same inputs, seed, and environment), including bug fixes and method corrections | Major |
| Changing values in a bundled dataset                                                                                                     | Major |
| Removing an obsolete or incorrect method                                                                                                 | Major |

Notes:

- Result changes are about our code, not the environment. A result change is a
  change to what micropraxis computes: an algorithm, a default, input handling,
  or random-number use. Differences that come from the environment (the OS,
  compiler, BLAS/LAPACK, the R version, or the versions of the packages
  micropraxis builds on) are not result changes, and neither is floating-point
  noise from reordering operations in a computation that is mathematically the
  same. Across environments, reproducibility is best effort: compiled code and
  iterative fits may give slightly different numbers on different machines.
- What counts is the intent of a change; test tolerances are a backup.
  Structure (classes, names, dimensions, types) and the number and order of
  random draws are exact, because our code determines them. A deliberate change
  to what is computed should be a major bump even when it moves results by less
  than a reference test's tolerance, since the test can't see it.
- Raising the minimum R version is minor because installation should then fail,
  so no results change silently. It shouldn't happen in a patch, and `Depends`
  in `DESCRIPTION` and the README's minimum-R section should change together.

## Public interface

### Covered

Changes to these follow the version bump table:

- Exported functions: names, arguments, argument order, defaults, accepted
  input, and return structure
- Public fields: every list element of a micropraxis object, documented per
  class with a name, type, shape, and meaning
- Class names, as used by `inherits()` and S3 dispatch
- Condition classes, as listed in `?micropraxis_conditions`
- Bundled datasets

### Not covered

These may change, even incompatibly, without any version increment:

- Non-exported code, and anything reached with `:::`, `unclass()`, or `attr()`
- Text from `print`, `format`, and `summary` methods, and the wording of
  messages (users should use fields or accessors for anything they depend on)
- Every field of a condition, including `message` and `call`, since they
  describe the problem for a reader rather than for code (handle conditions
  by class)
- Serialized objects (`saveRDS()`) loaded across major versions, including
  what `read_provenance()` returns for them
- Modifying an object in place, for example with `$<-`, `[[<-`, or `attr<-`;
  micropraxis functions may reject an edited object

### Public fields and internal data

- Every list element of a micropraxis object is a public field. Each class
  documents its fields on the help page of the function that creates it.
- Internal data is stored in attributes whose names start with `micropraxis_`.
  Attributes are not covered by these guidelines.
- A field has no accessor function. Exported accessors exist only to read
  internal data (`sample_ids()`, `provenance()`) or to compute a value
  (`sample_count()`).
- Adding a public field is a minor change. Removing, renaming, or changing the
  type of one is a major change, and so is moving a field's data into an
  attribute.
- Each class has a test that pins its field names.
- Indexing by position, such as `x[[2]]`, is not covered, because positions
  change when fields are added.

### Saved objects

Each object records the major version that created it, and each step of its
provenance records the full version that ran it. Exported functions that receive
an object from a different major version, older or newer, stop with a message
naming that version and how to rebuild the object. This includes printing and
`provenance()`.

This is deliberate, even though majors may come often. A major version can
change what is computed, so continuing from an object made by another major
would mix results from two versions. Rebuilding is the intended fix: users who
update in the middle of a project rebuild their saved objects, and users who
pin a version for a study never notice. Few users load old saved objects, and
those who do would have to reconcile the mixed versions anyway.

The one exception is `read_provenance()`, which reads the provenance of an
object from any major version, so users can see how it was made before
rebuilding it. It is best effort: it warns when the object is from another
major version, may only guess at the layout of a major version it doesn't know,
and is not covered by these guidelines. Supporting it costs little per major:
usually one more entry pointing at the previous major's reader, plus a fixture
and a test (see AGENTS.md, Provenance readers).

## Deprecation and removal

Because every breaking change needs a major bump, majors should be cheap. So
there is no minimum waiting period, only an ordering: users should see a
warning before a removal whenever the old method still gives sound results.

- **Superseded but sound.** Mark it deprecated and warn in a minor release,
  naming the replacement. Remove it in the next major.
- **Obsolete or incorrect.** Remove it, or change its results, in the next major
  with no prior deprecation. The explanation goes in `NEWS.md`.
- **Stubs.** A removed function stays as a defunct stub that stops with the
  reason and the replacement, so users see why it went instead of "could not
  find function". Stubs are kept for at least one major, and may be kept
  longer; if they pile up, older ones can be removed. A removed name should be
  reused only in a major release, with a `NEWS.md` entry.
- **Errors in earlier releases.** Users who pinned a version never see the fix.
  `NEWS.md` gets a "Known issues in earlier versions" entry naming the affected
  functions and version range.

## Lifecycle labels

An exported function without a label is stable: documented, tested, and covered
by these guidelines. Only non-stable functions carry a label.

| Label      | Meaning                                                   |
| ---------- | --------------------------------------------------------- |
| superseded | Still sound, but a better method exists; no new features  |
| deprecated | Warns on use; removed in the next major                   |
| defunct    | Removed; a stub stops with the reason and the replacement |

A function's label goes on the first line of its help page.

## Evidence rule

Exported functions shouldn't report a test statistic, p-value, interval, or
uncertainty estimate (such as a variance or standard error) without a
documented basis for trusting its error-rate behavior. For example, intervals
built from an uncertainty estimate should contain the true value at the stated
rate. Any one of these counts as a basis:

- An evaluation in the published literature.
- An established implementation of the method by a group whose work we have
  reason to trust, for example from reading its code or validating it, which
  our implementation follows.
- Our own validation experiments, included as vignettes, preprints, etc.

If our own experiments show that a method does not behave as claimed, that
evidence may win over any of the above, and the method may be marked as obsolete
or incorrect (see Deprecation and removal).

The function's Validation section should describe its basis, so users can
judge it for themselves.

## Reproducibility practices

- **Few dependencies.** Dependencies are kept to base and recommended R
  packages plus Rcpp (see AGENTS.md, Dependencies). `Suggests` packages
  (plotting, tests, vignettes) should never affect results.
- **Reference tests.** Exported functions that draw random numbers or fit a
  model iteratively should have a reference test: a small input and a fixed
  seed, with the expected output written in the test, or in a snapshot when it
  is too large to write out. Outputs are compared at a relative tolerance of
  1e-6, or a looser one, with a comment saying why, where an iterative fit
  differs more across platforms. Snapshots round the output to six significant
  digits instead. To pin the number and order of random draws, the test also
  compares the next `runif(1)` after the call exactly. Deterministic functions
  need no separate reference test when their unit tests already check exact
  expected values. Changing a reference test's expected values means a major
  bump with a `NEWS.md` entry.
- **Releases.** Every release is a git tag (`1.2.3`) with a Zenodo DOI. Papers
  and tutorials should cite the exact version and DOI.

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
6. Run the full checks (the "test everything" sequence in AGENTS.md, Preferred Commands).
7. Set the version in `DESCRIPTION`.
8. For a major release, add the new major to `provenance_readers` and run
   `just generate_provenance_fixture`, then rerun the tests (see AGENTS.md,
   Provenance readers). The tests fail until both are done. For `1.0.0` only,
   `major_1.rds` already exists from development: delete it first, since the
   script won't overwrite it, so the fixture comes from the release itself.
9. Commit, and tag `X.Y.Z` on GitHub. Check that the release has a Zenodo DOI,
   and copy the `NEWS.md` entry into the GitHub release notes.
10. Return the development version to `.9000`.

GitHub is the source of truth. Once micropraxis is on CRAN, which asks
maintainers to space submissions by roughly one to two months, CRAN versions
may skip numbers. `NEWS.md` describes every version, including skipped ones.
