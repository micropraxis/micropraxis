# Architecture

This is a decision log: the reasoning behind changes, and what changed.
It is not a statement of current rules. For those, see
[AGENTS.md](https://micropraxis.github.io/micropraxis/dev/AGENTS.md),
which is the source of truth for code style, file organization, testing,
and documentation conventions, and
[VERSIONING.md](https://micropraxis.github.io/micropraxis/dev/VERSIONING.md),
which sets out the guidelines for versioning and releases. Entries here
may reference a rule without restating it.

Until 1.0.0, entries on the same topic are merged into one that states
the final decision, with a “Replaced:” or “Rejected:” note for
approaches that were dropped. From 1.0.0 on, the log is append-only: a
new decision gets a new entry, and an entry that overrides an older one
says “Supersedes ”. Light editing of old entries for clarity is still
fine; git history has the original wording.

## Decision Log

### 2026-07-21

- Split `filter_*` (logical vector/predicate) and `select_*` (character
  IDs or integer indices) into separate verbs, rather than having
  `filter`’s `where` accept every input type.
  - Rationale: they make different provenance claims. A filter is
    recomputable: run on new data, it can keep a different subset (“drop
    features without enough observations”). A selection always returns
    the same set (“we want features A, C, D because we know something
    about them”).
  - `select` accepts only indices or feature/sample IDs, not taxonomy or
    other metadata.
  - `select` normalizes its input and delegates to the internal
    `do_filter_*` helpers, reusing their edge-case handling. Calling the
    public `filter` functions would have added a second provenance step,
    so only the public functions add steps.

### 2026-07-23

- `divnet_community_estimates` does not group samples by the formula’s
  grouping variable.
  - Repeated identical values across samples can confuse new users, and
    users likely want to display groups. But grouping the output means
    grouping `sample_data`, changing IDs, and mapping samples to groups,
    which is arguably more confusing than the repetition. A separate
    grouped field adds complexity, and complicated formulas have no
    obvious grouping.
  - Downstream micropraxis functions handle the ungrouped form, so in
    practice this is a minor issue.

### 2026-07-28

- [`print.micropraxis_provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/print.md)
  gained two independent arguments rather than one combined mode enum:
  `layout` (`"pipeline"` or `"steps"`) for how steps are arranged, and
  `argument_style` (`"call"`, `"compact"`, `"full"`) for how step
  arguments are rendered.
  - The first argument was called `method` until 2026-11-29. It was
    renamed because `method` is also a result field naming the
    statistical method (`"shannon"`, `"aitchison"`).
  - Any layout combines with any style, so one enum would need a growing
    set of combined strings (`"steps_full"`, `"pipeline_compact"`, …).
  - Only `"call"` can show original variable names (`counts` rather than
    `<10 x 5 matrix>`), because it renders the recorded unevaluated call
    rather than evaluated values.
  - `"full"` does no truncation, so large values (e.g. a big count
    matrix) print in full. Accepted for now; a “write provenance to
    file” helper may be a better fix than truncating.

### 2026-07-29

- `print(provenance(x), layout = "steps")` annotates each step with the
  literature it relies on.
  - `citations/*.bib` is the source of truth: one file per step, named
    after it (`citations/linda.bib` for `step = "linda"`), mirroring the
    1:1 naming of steps and their functions.
  - `data-raw/citations.R` parses them at dev time with
    `bibtex::read.bib()` into lookup tables in `R/sysdata.rda`. This
    keeps `bibtex` out of runtime dependencies (`data-raw/` is
    `.Rbuildignore`d) and avoids hand-written `bibentry` literals;
    annotation is a couple of lookups plus `format.bibentry()`.
  - `R/citations.R` has small unexported helpers, not a public S3
    generic: the input is a step-name string with nothing to dispatch
    on, and `format_provenance_steps()` is the only consumer. A public
    “citations for this object” API is deferred until a second use case
    exists.
  - No `show_citations` toggle. `"steps"` always shows citations where
    they exist (there’s no clear case for the numbered layout without
    them); `"pipeline"` never does, since it is a compact, code-like
    `|>` chain.

### 2026-08-03

- Removed `R/generics.R`; each cross-class generic now gets its own file
  (current rule: AGENTS.md, File Organization).
  - Generics used to live in `R/generics.R` with their methods scattered
    across class files. That worked with one implementer per generic,
    but once methods must stay consistent with each other (edge cases,
    return type, NA policy), understanding one means reading the others,
    so they belong together.
  - (Should be) applied to every cross-class generic, even
    single-implementer ones, so file placement never depends on a
    judgment call.

### 2026-08-19

- [`linda()`](https://micropraxis.github.io/micropraxis/dev/reference/linda.md)
  takes one-sided formula objects for `fixed_effects` and
  `random_effects`, not character strings.
  - Character values and two-sided formulas are rejected: LinDA supplies
    the response, so a user-specified one would be ambiguous.
  - Formulas are the conventional R modeling interface, keep expressions
    and their environments, and avoid fragile string building and
    parsing. Same interface as
    [`divnet_community_estimates()`](https://micropraxis.github.io/micropraxis/dev/reference/divnet_community_estimates.md).
  - Provenance records the evaluated formulas, like other evaluated
    arguments. (May need revisiting if provenance objects get too
    heavy.)

### 2026-08-21

- The constructor errors on any all-zero sample or feature
  (`micropraxis_argument_error`, `data_type == "counts"` only).
  `filter_samples`/`select_samples` gained `drop_empty_features` and
  `filter_features`/`select_features` gained `drop_empty_samples`
  (default `TRUE`), which also drop any feature/sample the filter leaves
  all-zero. This replaces the old warn-and-leave-it-broken behavior.
  - “No empty margins” is enforced in one place. Apart from grouping,
    `filter_*`/`select_*` are the only ways to subset a dataset, so if
    they never return an object that violates it, nothing downstream has
    to re-check.
  - Cascading doesn’t violate explicit-over-implicit: it is a logical
    consequence of the filter the caller asked for (e.g. removing the
    only feature a sample had reads in), not a separate decision. A
    warning was worse on our own terms: easy to miss, unstructured, and
    absent from the audit trail.
  - The cascade reuses `do_filter_samples`/`do_filter_features`, so it
    gets the same consistency handling (dimnames, `sample_data`/taxonomy
    subsetting) as a normal filter.
  - One level of cascade is provably enough. Say removing features
    empties sample 1, and the cascade drops it. For that to empty a
    surviving feature N, N’s only nonzero count would have to be in
    sample 1 – but then sample 1 wasn’t empty. So the cascade only
    removes entities whose nonzero counts all lay in the directly
    removed set, and dropping them can’t empty anything that survived.
    The mirror call to the sibling `do_filter_*` with its `drop_empty_*`
    argument `FALSE` is therefore a self-check that should be
    unreachable; if it fires, the reasoning or the implementation has a
    bug.
  - By the same argument, the cascade alone can’t remove every remaining
    sample or feature. If that happens, the direct filter
    (`where`/`keep`) caused it, and the direct filter’s minimum-size
    validation is what should catch it.
  - Provenance records the `drop_empty_*` argument, but not which
    samples/features were cascade-dropped. That’s planned, and should
    land before leaning on “more auditable than a warning”, since the
    trail currently says cascading could have happened, not what it did.
  - `select_*` cascades like `filter_*`. Making it error instead was
    considered (an explicit selection that empties a margin is more
    likely a mistake), but rejected for API coherence;
    `drop_empty_* = FALSE` gives the strict behavior.
  - `all_zeroish()` treats `FALSE`/`"0"` as zero (via
    [`as.numeric()`](https://rdrr.io/r/base/numeric.html) +
    [`all.equal()`](https://rdrr.io/r/base/all.equal.html) tolerance),
    treats `NA` as non-zero (a margin with an `NA` isn’t asserted
    empty), and rejects factors
    ([`as.numeric()`](https://rdrr.io/r/base/numeric.html) gives the
    level code, so `factor("0")` must not count as zero).
  - Only counts are checked; proportions and CLR data need more thought.

### 2026-10-02

- Exported functions are named by the first rule that fits: the field’s
  canonical method name, a verb phrase for an action on an object, a
  noun phrase for a returned report or measurement, or a noun for an
  accessor (rule: AGENTS.md, Function names).
  - This wrote down the pattern the names already followed. R has no
    namespaces, so consistent names keep the growing export list
    predictable and discoverable by tab completion.
  - One exported function per method, not one function with a `method`
    argument. A dispatcher’s signature is the union of every method’s
    arguments, and its docs must say which apply to which method.
    Separate functions each validate their own arguments and required
    data state, are each one unit to test, and are named directly in
    provenance.
  - Rejected: one dispatcher per family (`alpha(method = )`), for the
    reasons above; separate dispatchers for subfamilies (`alpha()` and
    `phylogenetic_alpha()`), since users would have to remember which
    family a method belongs to; and a uniform verb prefix
    (`calculate_shannon()`, `run_pca()`), since the field’s names are
    shorter and already familiar.
  - Thin wrappers over several methods may be added when there is a
    concrete need, but never in place of the per-method functions.

### 2026-11-15

- [`micropraxis()`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis.md)
  gained `drop_empty_samples` and `drop_empty_features` (both default
  `FALSE`), so count tables with all-zero margins can be constructed at
  all.
  - The constructor enforces “no empty margins” (2026-08-21) and is the
    only way to build a dataset. Without an opt-in, such a table can’t
    enter micropraxis unless the user edits it first, outside the
    provenance chain.
  - Two arguments, because the consequences differ: dropping samples
    removes observations (and `sample_data` rows); dropping features
    removes taxa (and taxonomy rows). An empty margin the user didn’t
    opt in to dropping still errors.
  - Default `FALSE`, unlike the filters’ `drop_empty_*` default of
    `TRUE`. There, the cascade follows from a filter the caller asked
    for; in the constructor nothing was asked, so dropping would be a
    decision made for the user. The error names the arguments to pass.
  - No cascade needed: in a raw table, removing all-zero rows can’t
    change any column sum and vice versa, so both sets are computed from
    the original table and removed in one pass. (The 2026-08-21
    one-level argument doesn’t come into play.)
  - Minimum-size checks (at least two features, at least one sample)
    apply after dropping. The early check on raw input stays as a fast
    failure, since dropping only shrinks the table. If the drop is what
    leaves too few, the error says so instead of reporting a bare size
    violation on data that looked big enough.
  - `sample_data` and taxonomy are subset with the counts.
  - The subsetting step (counts, `sample_data`, taxonomy, stored IDs)
    was extracted from `do_filter_samples`/`do_filter_features` into one
    internal helper with no validation or policy, giving the consistency
    logic one home now that the constructor also needs it. The filters
    keep their own argument checks and cascade policy.
  - Provenance records both flags and the original pre-drop inputs, so
    the recorded call reproduces the object. Which samples/features were
    dropped isn’t recorded yet; this is the same deferral as for the
    filters (2026-08-21), and both should land together. Open point:
    `args` holds evaluated call arguments, and `"compact"`/`"full"`
    print each as an argument, so derived output like dropped IDs
    probably needs its own field on the step.
  - The constructor only builds counts, so only counts are covered;
    proportions and CLR remain open (2026-08-21).

### 2026-11-23 to 2026-11-29: pre-1.0 review

Decisions made while preparing the exported surface for 1.0.0. Each was
revised several times during that week; these entries state where they
ended up.

- Versioning policy adopted. Rules:
  [VERSIONING.md](https://micropraxis.github.io/micropraxis/dev/VERSIONING.md);
  user-facing explanation: the `reproducibility_versioning` vignette.
  - Any change to results for the same inputs and seed is a major bump,
    bug fixes included. Majors are cheap, so a pinned analysis never
    changes silently and an unpinned one is warned by the version
    number.
  - No experimental exemption: exported means stable. Unproven code
    lives on per-feature `experimental-<feature>` branches, in its own
    files, so promotion to `main` (a minor bump) is a file-level move.
    Branches needn’t track `main`; a long-parked one may need
    rebuilding.
  - No `0.y.z` phase. The repo goes public at `1.0.0.9000`, and `1.0.0`
    is tagged before any manuscript submission, after a final review of
    the exported surface.
  - Defunct stubs are kept for at least one major, on one help page:
    users who pin and skip majors most need the message. They may be
    kept longer; if they pile up, older ones can be removed. A name is
    reused only in a major release, with a `NEWS.md` entry.
  - “Same results” covers what micropraxis computes, not the environment
    (compiled code, BLAS/LAPACK, OS, R version). With the environment
    fixed, the algorithm, defaults, input handling, and random-number
    use don’t change without a major bump. Across environments it is
    best effort: structure and random-number use are exact; numbers
    match at each reference test’s tolerance. A deliberate change to
    what is computed is major even within tolerance.
  - Raising the minimum R version is minor: installation fails loudly
    and no results change silently.
- Evidence rule (rule: VERSIONING.md, Evidence rule): no test statistic,
  p-value, interval, or uncertainty estimate is exported without a
  documented basis for trusting it. Any one of three bases counts: a
  published evaluation, an established implementation we have reason to
  trust and follow, or our own validation experiments.
  - Variances and standard errors are covered alongside test statistics,
    p-values, and intervals: they exist to become intervals or feed
    downstream tests.
  - A trusted implementation counts as a basis because requiring a
    published evaluation or our own simulation would rule out sound
    methods, such as the variances of
    [`aitchison_distance()`](https://micropraxis.github.io/micropraxis/dev/reference/aitchison_distance.md)
    on DivNet estimates, which follow DivNet’s implementation but were
    never evaluated in print. Some trust in other groups’ methods is
    unavoidable; reading their code or working with them is a reasonable
    basis, and our own contrary evidence still overrides it.
  - The Validation section must name which basis a function rests on, so
    users can weigh it themselves.
  - Replaced: the first version (11-23) accepted only published
    evaluations and our own experiments.
- Class names are the type contract. Users and package code test types
  with [`inherits()`](https://rdrr.io/r/base/class.html) on the names
  documented in
  [`?micropraxis_classes`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)
  and
  [`?micropraxis_conditions`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md);
  there are no `is_*` predicates for classes, exported or internal.
  - Class names were already public (S3 methods,
    [`tryCatch()`](https://rdrr.io/r/base/conditions.html) handlers,
    `expect_error(class = )`), so each predicate was a second name for
    the same fact, with its own docs and major-version cost to remove.
    The help pages solve the memorability problem the predicates were
    added for.
  - Internal helpers (`is_dataset`, `is_state`, `is_provenance`,
    `is_micropraxis`) were one-line aliases for
    [`inherits()`](https://rdrr.io/r/base/class.html): a name to learn
    that hid no logic.
  - Class names keep the `micropraxis_` prefix: unprefixed names like
    `alpha` risk silent mis-dispatch with other packages.
  - Replaced: each class used to have an exported `is_*` predicate,
    named without the prefix (`is_alpha`, plus a package-wide
    `is_micropraxis()`; 2026-08-24). All 22 were unexported on 11-23,
    and the four kept as internal helpers were removed on 11-24.
    Unexporting was free before 1.0.0; re-exporting later would be a
    minor bump.
- Object interface: every list element of a micropraxis object is a
  public field; internal data lives in attributes named `micropraxis_*`,
  which are not covered by versioning (rule: VERSIONING.md, Public
  fields and internal data).
  - Moved to attributes: provenance, dataset state, sample/feature IDs,
    the major-version stamp, and community estimates’
    `data_type`/`log_base`. The latter stay plain attributes, not a
    state object, so folding them into one later is non-breaking.
  - `data_type` and `log_base` are internal, with no exported accessor.
    They are bookkeeping: `data_type` backs the package’s consistency
    checks (`assert_data_type()`), and `log_base` feeds change-of-base
    calculations
    ([`linda()`](https://micropraxis.github.io/micropraxis/dev/reference/linda.md)).
    A user who needs to know what was done to their data, such as the
    base to report in a manuscript, reads it from provenance, which
    records it with the step that used it (`clr`, `shannon`).
    - Contrast `method` on alpha diversity results, which is a field:
      users may put Shannon and Simpson side by side in one table or
      plot, so each result has to say which it is. Nobody plots Shannon
      values with different log bases together, so the base is a fact
      about how a result was made, which is what provenance is for. For
      the same reason, alpha results have no `log_base` field.
    - Replaced: `data_type()` and `log_base()` were exported generics,
      so the internal attributes were public after all. State errors
      describe the data in words (“the data hold counts”) and keep the
      codes in their `current` and `expected` fields.
  - Users will read anything reachable with `$`, so every list element
    is treated as public rather than distinguishing documented from
    undocumented fields. [`attr()`](https://rdrr.io/r/base/attr.html) is
    a visible line, and VERSIONING.md already excluded it.
  - Fields are read with `$`. Exported accessors exist only for internal
    data
    ([`sample_ids()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_ids.md),
    [`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md))
    or computed values
    ([`sample_count()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_count.md)).
    A getter for a field couldn’t hide a storage change, since the field
    is already frozen; it only added a second public name with its own
    docs, tests, and removal cost. Most result classes (`linda`,
    `permanova`, `permdisp`, …) never had field getters anyway. Package
    code reads fields with `$` too.
  - Editing objects in place is unsupported rather than blocked.
    Entry-point validation is the protection; stored IDs let it catch
    edits to `counts`. Enforcement can still be added later; it would
    only break uncovered usage.
  - Replaced: field protection, with custom `$`, `[[`, and assignment
    methods and an allowlist of public names (unknown names errored with
    a suggestion; integer indexing and assignment errored). `$` had to
    tell package code from user code (`topenv(parent.frame())`), since
    package code touches fields in ~300 places, which is implicit and
    slows every `$`. A strict `[[` broke ordinary R:
    [`str()`](https://rdrr.io/r/utils/str.html), default
    [`summary()`](https://rdrr.io/r/base/summary.html)/[`format()`](https://rdrr.io/r/base/format.html),
    and
    [`lapply()`](https://rdrr.io/r/base/lapply.html)/[`Map()`](https://rdrr.io/r/base/funprog.html)
    over objects, including the package’s own
    [`Map()`](https://rdrr.io/r/base/funprog.html) over provenance
    steps. It also isn’t what users expect from S3 lists.
- Saved objects are checked against the running major version (rule:
  VERSIONING.md, Saved objects).
  - Kept even though majors may be frequent, since every result-changing
    fix is one. Few users load old saved objects. One who updates
    mid-project rebuilds them, which is intended: continuing from
    another major’s object mixes results from two versions, which they
    would have to reconcile anyway. The per-major cost for developers is
    small: a `provenance_readers` entry, usually pointing at the
    previous major’s reader, plus one fixture and one test.
  - Rejected: refusing only objects whose layout changed. A major can
    change results without changing the layout.
  - Two records answer different questions: each object carries a
    major-version stamp (“can this code read it?”), and each provenance
    step records the full version that ran it (“what exactly ran?”).
    Neither needs keeping in sync: other majors are refused before any
    transform, so a stamp copied forward is always accurate, and step
    versions are written once.
  - The stamp is the `micropraxis_major_version` attribute, so it is
    internal data.
  - Both newer and older majors are rejected; either may have an unknown
    structure.
  - Every exported entry point checks, including `print`,
    [`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md),
    and the accessors, so compatibility isn’t decided function by
    function. Field reads with `$` aren’t checked, but every exported
    function that uses an object is.
  - All constructors go through `new_micropraxis_object()`, which sets
    the root class and stamp; `audit_*` treats a missing or wrong stamp
    as a package bug. Validators check the version before the fields, so
    a structure error can’t mask the real cause.
  - `micropraxis_version()` is the only place the version is read, so
    tests can mock it. It uses
    [`getNamespaceVersion()`](https://rdrr.io/r/base/ns-reflect.html)
    rather than
    [`packageVersion()`](https://rdrr.io/r/utils/packageDescription.html),
    so the stamp describes the loaded code even after a reinstall
    mid-session, and it is cheap enough to need no cache (a cache would
    capture install-time values or leak mocked versions between tests).
  - Development builds stamp the current major and get no compatibility
    guarantee. Rejected: disabling the check in them, since tests and CI
    would never exercise it, and GitHub installs would lose the
    protection.
- [`read_provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/read_provenance.md)
  reads provenance from objects of any major version, best effort. It is
  the one exception to refusing other majors, since provenance is what
  you need to rebuild an object.
  - Separate from
    [`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md):
    dispatch on a foreign class can fail, class methods assume the
    current structure, and
    [`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md)
    returns a live object.
    [`read_provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/read_provenance.md)
    has only a default method, reads through
    [`unclass()`](https://rdrr.io/r/base/class.html), and returns a
    plain data frame.
  - `provenance_readers` maps each major to a layout reader, chosen by
    the object’s stamp, so the layout can still change in a major.
    Rejected: trying readers until one succeeds, since a reader can
    succeed on the wrong layout.
  - With no reader for the major (newer, or unstamped), the layout 1
    reader is tried with a warning; if that fails, the usual version
    error.
  - One fixture per major, never regenerated, which deliberately stores
    class names.
- Condition classes: `micropraxis_error`, `micropraxis_warning`, and
  `micropraxis_message` are the roots, and conditions do not inherit
  from `micropraxis` (rule:
  [`?micropraxis_conditions`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_conditions.md)).
  - Replaced: condition class vectors used to end in `micropraxis`. That
    made `inherits(e, "micropraxis")` match caught conditions as well as
    data and result objects, and put a class after `condition`, which
    should be last.
  - `micropraxis_data_error`: the arguments are valid, but the method
    cannot produce a result for these data (a mixed model that doesn’t
    converge, data with zero total variance). If a check of the
    arguments could have caught it up front, it is an argument error
    instead. These used to be argument errors, which told users to fix
    their call when the fix was to rethink the data or model. Rejected
    names: `fit_error` (too narrow) and `computation_error` (reads like
    a package bug).
  - Renamed `micropraxis_assertion_error` to
    `micropraxis_argument_error` (internally, `stop_assertion()` to
    `stop_argument()`). Once data errors were split off, the class meant
    “an argument breaks a documented requirement checked up front”, and
    “assertion” named how the error is raised, not what went wrong. In
    most languages a failed assertion also signals a broken internal
    invariant, which is what `micropraxis_internal_error` is for.
    Rejected names: `input_error` (data is input too, blurring the line
    with data errors), `validation_error` (same problem as “assertion”),
    `value_error` (borrowed from Python, where it pairs with a
    `TypeError` we don’t have), and `invalid_argument_error`
    (redundant).
  - Error classes are flat: each error has exactly one class below
    `micropraxis_error`. Rejected: making `micropraxis_argument_error`
    the parent of `micropraxis_state_error` and
    `micropraxis_dispatch_error`, which are also caused by the user’s
    arguments. Each class already answers a different question (what to
    run first, wrong kind of object, wrong value), `micropraxis_error`
    catches all of them, and nothing needs the grouping. Adding a parent
    later would change what existing handlers catch, so this was decided
    before 1.0.0.
- Renamed the main data class from `micropraxis_mpd` to
  `micropraxis_dataset`, with its internal helpers.
  - “mpd” named only the package; “dataset” says what the object is: a
    sample-by-feature table bundled with its sample data, taxonomy,
    state, and provenance.
  - Rejected `counts`/`table` (wrong after
    [`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md)),
    `community` (reads as the observed counterpart of
    `micropraxis_community_estimates`), `experiment` (implies a design
    structure), and `data` (vague, and overloaded in R).
  - Class renames must happen before 1.0.0: the class attribute is
    stored in saved objects, so a later rename breaks dispatch on them.
  - The dataset’s `counts` field keeps its name after
    [`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md),
    unlike the class. The values are still counts, CLR-transformed, and
    every neutral name (`values`, `table`, `abundances`) is vaguer for
    the common case. Provenance shows whether
    [`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md)
    was applied.
- Unexported `add_step()`, `append_step()`, and `new_provenance()`. They
  are internal provenance plumbing and were exported by mistake.
- Grouped feature IDs from
  [`group_features_by_taxonomy()`](https://micropraxis.github.io/micropraxis/dev/reference/group_features_by_taxonomy.md)
  join the taxonomy path with a fixed `;`, and names containing `;` in
  the grouped levels are rejected.
  - IDs are public output, so they must not depend on the data. A
    `separator` argument can be added later without breaking anything.
  - Replaced: the separator grew (`;`, `;;`, …) until no name contained
    it, which made each ID depend on every other name and still merged
    paths whose names begin or end with `;`.

### 2026-11-30

- A dataset’s `sample_data` is always a data frame, with no columns when
  the user gives none; its `taxonomy` is `NULL` when absent.
  - The rows of `sample_data` are the samples, which always exist, so a
    table with no variables still describes them accurately. Every
    consumer either subsets its rows or looks up a named column, and
    both work on a zero-column table without a special case. A taxonomy
    with no ranks would hold nothing usable, so its absence is real and
    code branches on it.
  - `NULL` sample data would need
    [`is.null()`](https://rdrr.io/r/base/NULL.html) guards wherever rows
    are subset, and would give a silently wrong result in
    [`divnet_community_estimates()`](https://micropraxis.github.io/micropraxis/dev/reference/divnet_community_estimates.md):
    `model.matrix(~ 1, NULL)` has no rows, where a zero-column data
    frame gives one intercept row per sample. It would also give “no
    sample data” two representations, since users can already pass a
    zero-column data frame.
  - Replaced: the default was a single `sample_id` column duplicating
    the row names, required by a check that `sample_data` have at least
    one column. Nothing else relied on the column, and since a
    user-supplied table never had it, no code could. The check was
    dropped: a table with no variables is unusual but well-defined.

### 2026-12-29

- Reporting is manual for now: users keep the datasets before and after
  each step and pass them to
  [`dataset_comparison()`](https://micropraxis.github.io/micropraxis/dev/reference/dataset_comparison.md)
  (filtering) or
  [`taxonomy_grouping_summary()`](https://micropraxis.github.io/micropraxis/dev/reference/taxonomy_grouping_summary.md)
  (taxonomy grouping). Automatic tracking is deferred until we learn
  which numbers people report.
  - Tables are plain data frames keyed by row names; reports are result
    classes without provenance, so fields can be added as minor changes.
  - `NA` in `group_by` is an error, so every sample is accounted for.
  - [`dataset_comparison()`](https://micropraxis.github.io/micropraxis/dev/reference/dataset_comparison.md)
    accepts only counts and checks lineage through the data, not
    provenance.
  - The taxonomy summary shares its feature-to-group mapping with
    [`group_features_by_taxonomy()`](https://micropraxis.github.io/micropraxis/dev/reference/group_features_by_taxonomy.md),
    so the two can’t disagree.
