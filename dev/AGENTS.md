# AGENTS.md

Guidelines for contributors to this repository, human or AI. Anything
binding on how code is written, organized, tested, documented, or
committed lives here, regardless of who or what is doing the committing.
A short section at the end covers mechanics specific to AI coding
assistants.

## Character Encoding

In source files (R, C++, headers), restrict all code, identifiers, and
comments to ASCII. No smart quotes, em-dashes, or non-breaking spaces.
Unicode is only permitted in user-facing string literals when explicitly
required, or in citations/references in function docs.

## Code Style

- Base R only. No tidyverse, no rlang, no magrittr. Use the base pipe
  (`|>`) and base R idioms throughout.
- Mandatory S3 generics. All public accessors and object operations must
  be S3 generics, even if they currently have only a single default or
  class method.
- Use micropraxis conditions (`stop_argument`, `warn_micropraxis`, etc.)
  rather than standard `stop`, `warn`, etc. Every condition that a
  user’s input or arguments can trigger names the user’s call to the
  public function, not an internal helper: capture it once at the top of
  the public function (`sys.call(-1L)` in an S3 method, which gives the
  generic as the user wrote it rather than the dispatched method;
  [`match.call()`](https://rdrr.io/r/base/match.call.html) in a plain
  function) and pass it down as `call`. Don’t pass function names as
  strings. Internal errors (`stop_internal`) name the user’s call where
  it is already in scope, or it is trivially known from context, but
  don’t add a `call` argument to a helper just for them.
- Validate arguments against correctness, not good judgment. Reject
  inputs that are ill-defined, ambiguous, or silently coerced into
  something else (`TRUE` taken as 1, a vector where a scalar is
  expected, a proportion that clips every value). Accept inputs that are
  unusual but well-defined; it is not the package’s job to second-guess
  them. When it is unclear which side an input falls on, reject it:
  loosening a check later is a minor change, but tightening one is a
  major change.
- No abbreviations in public-facing names. Functions, S3 generics,
  methods, arguments, fields, data frame columns, and generated labels
  that are exported or otherwise part of the public API must use full
  words (`sample_count`, not `nsamples`; `feature_count`, not `nfeat`).
  Abbreviations are acceptable only in test code, local variables, or
  other code that never crosses the package boundary. Acronyms are
  allowed only when they are the published name of a method (LinDA,
  PERMANOVA, DivNet) or the dominant term in the field, so that spelling
  them out would make the name less recognizable (CLR, PCA, ID).
  Shortenings taken from other packages’ function names (`cmult` from
  zCompositions’ `cmultRepl`) and general-purpose shortenings (`max`,
  `min`, `num`) are not allowed.
- Every name the package creates for users uses snake_case, with no
  exceptions: functions, arguments, fields, data frame columns, and
  generated labels such as matrix dimension names (`pc1`, not `PC1`).
  This covers names, not data values. Categorical values in the bundled
  datasets (`moving_pictures`) are PascalCase (`LeftPalm`), because R
  pastes a factor level onto its variable name to make model terms, and
  `body_siteLeftPalm` reads better than `body_siteleft_palm`. Do not
  change them to snake_case.
- Identify rows of returned tables the way base R does. A field of a
  result object whose rows each stand for one sample, feature, or group,
  whether a matrix or a data frame, carries that ID as row names and not
  also as a column.
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) methods
  flatten a result for joining and plotting: they put IDs in columns
  (`sample_id`, `feature_id`) and leave row names unset, since their
  rows are often not keyed by a single ID and
  [`merge()`](https://rdrr.io/r/base/merge.html) and
  [`rbind()`](https://rdrr.io/r/base/cbind.html) drop or mangle row
  names. Keys that are values rather than IDs, such as cutoffs, are
  always columns. Dimnames are unnamed (`names(dimnames(x))` is `NULL`);
  the ID columns of
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) output
  carry those names instead.
- Prefer clear, explicit code over clever abstractions.
- Prefer simple solutions that make the intended behavior obvious.
- Do not introduce abstractions until they solve a real, demonstrated
  problem.
- Make important behavior explicit rather than hiding it behind
  unnecessary indirection.
- Do not introduce a new pattern merely because it is technically
  possible.
- Use `match_choice()` and
  [`switch()`](https://rdrr.io/r/base/switch.html) for dispatch. Do not
  use [`match.arg()`](https://rdrr.io/r/base/match.arg.html): it accepts
  unambiguous prefixes, which would make prefix matching part of the
  public API. Vendored code may keep its
  [`match.arg()`](https://rdrr.io/r/base/match.arg.html) calls.
- Always use `drop = FALSE` when subsetting matrices or data frames.
- Keep functions focused on a single responsibility.
- Prefer existing project conventions over introducing a new style.
- Use descriptive names.
- No unsolicited changes. Do not modify lines or files unrelated to the
  task. Do not refactor or restyle code that isn’t broken.
- Preserve existing comments. Do not remove, rewrite, relocate, or
  shorten existing comments unless the task explicitly requires updating
  the documented behaviour or the comment is demonstrably incorrect.
- Comments should explain why something is implemented a particular way,
  especially assumptions, invariants, edge cases, and non-obvious
  decisions. Do not add comments that merely restate what the code does.
- Inline rationale rather than appending it to the response. If an
  implementation requires documenting an assumption, invariant, edge
  case, or non-obvious testing rationale, put the comment adjacent to
  the relevant code or test.
- Do not leave placeholders, stubs, or knowingly incomplete
  implementations in generated code.

### Function names

Name each exported function by the first rule that fits:

1.  **Canonical method name.** If the field already has a name for the
    method, use it:
    [`shannon()`](https://micropraxis.github.io/micropraxis/dev/reference/shannon.md),
    [`pca()`](https://micropraxis.github.io/micropraxis/dev/reference/pca.md),
    [`permanova()`](https://micropraxis.github.io/micropraxis/dev/reference/permanova.md),
    [`linda()`](https://micropraxis.github.io/micropraxis/dev/reference/linda.md),
    [`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md),
    [`winsorize()`](https://micropraxis.github.io/micropraxis/dev/reference/winsorize.md),
    [`aitchison_distance()`](https://micropraxis.github.io/micropraxis/dev/reference/aitchison_distance.md).
2.  **Verb phrase.** A function that transforms an object, or acts on it
    in some other way, and has no canonical name is named for the
    action:
    [`filter_features()`](https://micropraxis.github.io/micropraxis/dev/reference/filter_features.md),
    [`select_samples()`](https://micropraxis.github.io/micropraxis/dev/reference/select_samples.md),
    [`replace_zeros_constant()`](https://micropraxis.github.io/micropraxis/dev/reference/replace_zeros_constant.md),
    [`group_features_by_taxonomy()`](https://micropraxis.github.io/micropraxis/dev/reference/group_features_by_taxonomy.md),
    [`read_provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/read_provenance.md).
3.  **Noun phrase.** A function that returns a report or measurement
    with no canonical name is named for what it returns:
    [`sample_statistics()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_statistics.md),
    [`group_overview()`](https://micropraxis.github.io/micropraxis/dev/reference/group_overview.md),
    [`dataset_comparison()`](https://micropraxis.github.io/micropraxis/dev/reference/dataset_comparison.md),
    [`taxonomy_grouping_summary()`](https://micropraxis.github.io/micropraxis/dev/reference/taxonomy_grouping_summary.md).
4.  **Accessor.** An accessor is a noun naming what it returns:
    [`sample_count()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_count.md),
    [`feature_ids()`](https://micropraxis.github.io/micropraxis/dev/reference/feature_ids.md),
    [`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md).

The constructor is named after the package:
[`micropraxis()`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis.md).

Verb phrases take plural objects (`filter_features`, `replace_zeros_*`),
and compound modifiers are singular (`sample_count`,
`feature_statistics`).

Give each method its own exported function
([`replace_zeros_constant()`](https://micropraxis.github.io/micropraxis/dev/reference/replace_zeros_constant.md),
[`replace_zeros_linda()`](https://micropraxis.github.io/micropraxis/dev/reference/replace_zeros_linda.md))
rather than one function with a `method` argument.

Vendored code keeps its upstream names; exported wrappers around it
follow these rules.

### S3 Classes

All package classes are prefixed with `micropraxis_`, and every data and
result class vector ends with the root class `micropraxis` (the least
specific label). This gives:

- `inherits(x, "micropraxis")`: broad package guard
- `inherits(x, "micropraxis_whatever")`: specific type check
- No collision risk on any of our class names
- Dispatch works as you would expect

Condition classes (`micropraxis_error` and its subclasses,
`micropraxis_warning`, `micropraxis_message`) do not carry the
`micropraxis` root, so the package guard never matches a caught
condition. Their roots are `micropraxis_error`, `micropraxis_warning`,
and `micropraxis_message`.

Class names are the public type contract. Do not write `is_*` predicates
for them, exported or internal; users, extension authors, and package
code test with [`inherits()`](https://rdrr.io/r/base/class.html).
Helpers that test something other than the class, such as
`is_winsorized()`, are fine but stay unexported. When adding, renaming,
or changing the class vector of a class, update
[`?micropraxis_classes`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
(`R/classes.R`), or
[`?micropraxis_conditions`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)
(`R/conditions.R`) for conditions.

List elements of a package object are public fields, covered by
VERSIONING.md. Store internal data (state, provenance, stored IDs) in
attributes named `micropraxis_*`, set through
`new_micropraxis_object()`, and read it with
`attr(x, name, exact = TRUE)` or the existing accessor.

## File Organization

Organize files according to conceptual responsibility rather than
arbitrary file size or chronology.

- Every generic that expresses an operation shared across two or more
  classes (accessors like
  [`feature_count()`](https://micropraxis.github.io/micropraxis/dev/reference/feature_count.md),
  algorithms like
  [`shannon()`](https://micropraxis.github.io/micropraxis/dev/reference/shannon.md))
  is co-located in a single file named after the generic: the generic
  definition, `.default`, and all class methods live together
  (e.g. `R/feature_count.R` contains `feature_count`,
  `feature_count.default`, `feature_count.wibble`,
  `feature_count.wobble`). This applies from the first implementation,
  even before a second class method exists, so file placement never
  depends on a judgment call.
- Exception: code not yet promoted to `main` (see VERSIONING.md) lives
  in `R/experimental-{name}.R`, with tests in
  `tests/testthat/test-experimental-{name}.R`, where
  [name](https://github.com/christopherkenny/name) is the `main` file it
  extends. On promotion it moves into `R/{name}.R`.
- Generics that describe a single class’s own representation or validity
  (`print.*`, `format.*`, `summary.*`, `is.*`, constructors, validators)
  stay in that class’s file, since there is nothing cross-class to keep
  consistent.
- Shared behavior should have a clear, discoverable home.
- Keep implementation details close to the abstraction they implement.
- Avoid scattering closely related behavior across unrelated files.
- Prefer the existing project organization when adding new code.
- Rule of thumb: if understanding one piece of code requires repeatedly
  jumping between several files to understand the behavior of one
  concept, consider whether those pieces should be co-located.

## Dependencies

Do not introduce new R package or C++ dependencies without explicit
approval. Minimal-dependency policy is a core design principle.

When considering a dependency, prefer an existing dependency if it
already provides the required capability. Do not add a dependency merely
to avoid a small amount of straightforward code.

### Vendored code

Last update of linda, winsorize, and other MicrobiomeStat functions was
against commit 11fb6e01f271c11bd8f6f1a97ad5a13908ab19a0, which was from
Jun 6, 2026.

## Testing

Tests should primarily describe observable behavior and project
requirements, not implementation details. The goal is to provide
confidence in important behavior while keeping the test suite
proportional to the complexity and risk of the change. Tests are code
and therefore carry a maintenance cost; do not add tests merely to
increase test count or coverage.

Write BDD-style tests using `describe()` and `it()`. Use `describe()` to
group by capability or behaviour; use `it()` for individual
specifications. Reserve `test_that()` for simple isolated assertions
that do not benefit from grouping. Nesting `describe()`/`it()` blocks
arbitrarily is fine and encouraged.

``` r

describe("scalar multiplication", {
  describe("when the scalar is positive", {
    it("scales all elements proportionally", {
      expect_equal(
        object = matrix(1:4, 2, 2) * 2,
        expected = matrix(1:4 * 2, 2, 2)
      )
    })
  })

  describe("when the scalar is zero", {
    it("produces an all-zero matrix", {
      expect_equal(
        object = matrix(1:4, 2, 2) * 0,
        expected = matrix(0, 2, 2)
      )
    })
  })
})
```

When writing or updating tests:

- Add tests for new behavior and meaningful bug fixes.
- Exercise the normal happy path with representative inputs.
- Identify behaviorally distinct outcomes, including successful results,
  validation failures, error handling, guard clauses, and early returns.
  Cover each meaningful behavior or outcome, but do not write separate
  tests merely because the implementation contains separate branches
  that produce the same observable behavior.
- Consider important boundaries and edge cases, such as empty inputs,
  `NULL` or `NA` where permitted, zero or negative values where
  meaningful, minimum or maximum boundaries, duplicate inputs, and
  invalid inputs. Choose cases that are actually relevant to the API and
  its requirements rather than mechanically testing every category.
- When concurrency, asynchronous operations, or ordering can affect
  behavior, consider overlapping, out-of-order, repeated, interrupted,
  or otherwise unusual operations as appropriate.
- Proactively look for cases the implementation may handle incorrectly
  or not handle at all. If a test exposes a genuine implementation bug
  or a missing requirement, fix the implementation as part of the task.
- Do not invent requirements merely to increase test coverage. An edge
  case only needs to be supported when it is consistent with the API,
  existing behavior, or the requirements of the task.
- Prefer the smallest set of tests that provides strong confidence in
  the behavior. A small or straightforward change should generally
  result in a small and straightforward test change; do not create large
  test matrices without a clear justification.
- Prefer tests that remain valid if the implementation is refactored.
- Keep tests isolated, deterministic, and free of unnecessary side
  effects.
- Use clear, descriptive test names that communicate the behavior being
  verified.
- Give each distinct behavior its own explicitly written `it()` block
  with concrete inputs and expectations. Do not run test cases in loops
  or generate them from case tables. Prefer a little repetition over
  indirection that obscures what is being tested; the test name and body
  should make the case clear without custom labels or diagnostic
  messages.
- Reuse existing test helpers and fixtures where appropriate.
- All public API functions must be tested.
- Tests for `R/{name}.R` go in `tests/testthat/test-{name}.R`.
- Use helpers and fixtures from `tests/testthat/helper-*.R` where
  appropriate.
- Use named arguments in expectations:
  `expect_equal(object = ..., expected = ...)`.
- Avoid writing tests solely to increase coverage numbers.

Run the narrowest relevant tests while developing, then run the broader
test suite when appropriate before considering the work complete.

## Documentation

Document public APIs and non-obvious behavior.

- Every exported function must have roxygen2 documentation.
- Internal functions do not need roxygen2 documentation. A plain comment
  above the function is sufficient if the purpose is not obvious from
  the name and signature.
- Public APIs should have documentation sufficient for a user to
  understand how and when to use them.
- Documentation should explain behavior, constraints, and important
  design decisions rather than restating implementation details.
- Wrap roxygen2 comments at 80 characters.
- Use sentence case for headings and US English spelling.
- Keep documentation close to the code or concept it describes when
  practical.
- Update documentation when a change makes existing documentation
  incorrect.

## Versioning

See
[VERSIONING.md](https://micropraxis.github.io/micropraxis/dev/VERSIONING.md).

### Provenance readers

[`read_provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/read_provenance.md)
reads provenance from objects saved by any major version, so every way
provenance has been stored must stay readable.

- `provenance_readers` (`R/read_provenance.R`) maps every major version,
  including the running one, to the reader for its provenance layout.
  Add an entry at each major release. Write a new reader
  (`read_provenance_v<N>`) only when the layout changed; otherwise reuse
  the previous major’s.
- Never change a reader for an old layout, since objects saved in that
  layout don’t change.
- Each released major has a fixture,
  `tests/testthat/fixtures/provenance/major_<N>.rds`, made once with
  `just generate_provenance_fixture` and never regenerated, and its own
  `it()` in `tests/testthat/test-read_provenance.R` that reads it.

Tests fail when the running major has no reader entry or no fixture.

## Git Hygiene

Keep commits small and purposeful. Ideally, each one should represent a
single logical change and leave the codebase in a working state.

- Write commit subject lines as imperative verb phrases (“Add”, “Fix”,
  “Remove”).
- Explain why a change was made in the commit body when the reason is
  not obvious from the diff.
- Do not mix unrelated refactoring, formatting, dependency updates, or
  feature work into the same commit.
- Before opening a PR or pushing to `main`, review the diff for
  accidental changes, debugging code, generated artifacts, and unrelated
  modifications.
- Before opening a PR or pushing to `main`, do a quick rebase pass:
  squash fixups, drop noise, and reorder where it helps.
- If the subject line describes multiple logical units, that is often a
  sign to split the commit.
- Commit only project files. Handle editor artifacts and local
  configuration through the appropriate ignore mechanisms.
- The commits in this repo are (mostly) a reasonable style reference.
- The commit history should ideally read as a sequence of meaningful
  changes rather than a work diary.

## Project Workflow

Use the project’s existing tooling and documented workflows.

- Always check the `justfile` first before running commands.
- Prefer the project’s standard commands for development, testing,
  linting, formatting, documentation, checking, and other workflows.
- Only use ad-hoc `Rscript --vanilla -e` if no `just` recipe fits.
- Do not create temporary `.R` files or one-off scripts when an existing
  project command can accomplish the task cleanly.
- If a task requires a new workflow or command, prefer adding it to the
  project’s standard tooling rather than relying on an undocumented
  local command.

### Setup

Run `just setup_dev` once after cloning. It enables the git hooks
(`just setup_git_hooks` does only that) and generates `.clangd` for
editor support and the C++ tests.

### Citations

Provenance cites the methods behind each step. `citations/` holds one
BibTeX file per provenance step, named after the step
(`citations/linda.bib` for the `linda` step), with one or more entries
for the works that step cites. A step without a file prints no
citations. After adding, removing, or editing a file, re-run
`just generate_citations_data` to regenerate `R/sysdata.rda`.

### AI-Assistant-Specific Mechanics

- If file editing tools are disabled or unavailable, provide the full
  code or documentation snippet(s) directly in the chat along with clear
  instructions on where to insert them.
- Treat AI-generated code the way you would a patch from an unfamiliar
  contributor: read it, understand it, and own it before committing.
- Do not make architectural changes merely because they seem cleaner in
  isolation. Follow the existing architecture unless the task explicitly
  calls for changing it.
- Before modifying code, understand the relevant surrounding code and
  existing conventions.
- Keep changes narrowly scoped to the requested task.
- Do not claim that code was tested, linted, built, or otherwise
  verified unless that actually happened.
- When a task is ambiguous, prefer the interpretation that makes the
  smallest reasonable change consistent with the existing project.
- If an implementation requires a significant architectural or
  dependency decision, explain the tradeoff before making a large
  change.

### Preferred Commands

- Test R: `just test`
- Test single R file: `just test_file <id>` (e.g., `just test_file clr`)
  - If multiple R files need to be tested, prefer `just test`, as it
    will be faster and the output will be simpler.
- Test C++: `just test_cpp`
- Document: `just document`
- Format: `just format` (the pre-commit hook from `just setup_git_hooks`
  rejects commits whose staged R files are not formatted with Air)
- Lint: `just lint` or `just lint_file <file>`
- Package check: `just check`

Tests run in parallel (see `DESCRIPTION`). Set `TESTTHAT_CPUS` to
control the number of processes, for example
`TESTTHAT_CPUS=4 just test`. The justfile runs R with `--vanilla`, so
`~/.Renviron` doesn’t apply to `just` recipes.

The C++ code is only fast when compiled with optimizations. devtools
builds (`load_all()`, and so `just test_file` and `just lint`) compile
at `-O0`, and micropraxis prints a startup message when attached to an
unoptimized build. `just test` builds with R’s default `-O2`, as users
and CI do; it always cleans and recompiles, so it never reuses an
unoptimized build. Use it for full test runs. `just compile` does just
the build, so a `load_all()` in your own R session afterwards won’t
recompile at `-O0`. Do not add `-O` flags to `src/Makevars`: R CMD check
reports them as non-portable.

To test everything, for example before a release:

    just document

    just test

    just clean_test_cpp_builds
    just test_cpp

    just check

### GitHub Actions

Full checks, test coverage, and the Air format check run on pushes to
`main`, on pull requests, and on pushes to `full-check`. Push to
`full-check` to run CI on work before it lands on `main`.
