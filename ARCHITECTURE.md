# Architecture

This is a decision log: the reasoning behind changes, and what changed, in the order it happened. It is not a statement of current rules -- for those, see [AGENTS.md](./AGENTS.md), which is the source of truth for code style, file organization, testing, and documentation conventions, and [VERSIONING.md](./VERSIONING.md), which sets out the guidelines for versioning and releases. Entries here may reference a rule without restating it.

## Decision Log

### 2026-07-21

- Split `filter_*` (logical vector/predicate) and `select_*` (character IDs or integer indices) into separate verbs, rather than having `filter`'s `where` accept every input type.
  - Rationale: they make different provenance claims. A filter is recomputable: run on new data, it can keep a different subset ("drop features without enough observations"). A selection always returns the same set ("we want features A, C, D because we know something about them").
  - `select` accepts only indices or feature/sample IDs, not taxonomy or other metadata.
  - `select` normalizes its input and delegates to `filter`, reusing its edge-case handling.
    - Open question: calling the public `filter` functions would add extra entries to the provenance record. Best approach not yet settled.

### 2026-07-23

- `divnet_community_estimates` does not group samples by the formula's grouping variable.
  - Repeated identical values across samples can confuse new users, and users likely want to display groups. But grouping the output means grouping `sample_data`, changing IDs, and mapping samples to groups, which is arguably more confusing than the repetition. A separate grouped field adds complexity, and complicated formulas have no obvious grouping.
  - Downstream micropraxis functions handle the ungrouped form, so in practice this is a minor issue.

### 2026-07-28

- `print.micropraxis_provenance()` gained two independent arguments rather than one combined mode enum: `method` (`"pipeline"` or `"steps"`) for layout, and `argument_style` (`"call"`, `"compact"`, `"full"`) for how step arguments are rendered.
  - Any layout combines with any style, so one enum would need a growing set of combined strings (`"steps_full"`, `"pipeline_compact"`, ...).
  - Only `"call"` can show original variable names (`counts` rather than `<10 x 5 matrix>`), because it renders the recorded unevaluated call rather than evaluated values.
  - `"full"` does no truncation, so large values (e.g. a big count matrix) print in full. Accepted for now; a "write provenance to file" helper may be a better fix than truncating.

### 2026-07-29

- `print(provenance(x), method = "steps")` annotates each step with the literature it relies on.
  - `citations/*.bib` is the source of truth: one file per step, named after it (`citations/linda.bib` for `step = "linda"`), mirroring the 1:1 naming of steps and their functions.
  - `data-raw/citations.R` parses them at dev time with `bibtex::read.bib()` into lookup tables in `R/sysdata.rda`. This keeps `bibtex` out of runtime dependencies (`data-raw/` is `.Rbuildignore`d) and avoids hand-written `bibentry` literals; annotation is a couple of lookups plus `format.bibentry()`.
  - `R/citations.R` has small unexported helpers, not a public S3 generic: the input is a step-name string with nothing to dispatch on, and `format_provenance_steps()` is the only consumer. A public "citations for this object" API is deferred until a second use case exists.
  - No `show_citations` toggle. `"steps"` always shows citations where they exist (there's no clear case for the numbered layout without them); `"pipeline"` never does, since it is a compact, code-like `|>` chain.

### 2026-08-03

- Removed `R/generics.R`; each cross-class generic now gets its own file (current rule: AGENTS.md, File Organization).
  - Generics used to live in `R/generics.R` with their methods scattered across class files. That worked with one implementer per generic, but once methods must stay consistent with each other (edge cases, return type, NA policy), understanding one means reading the others, so they belong together.
  - (Should be) applied to every cross-class generic, even single-implementer ones, so file placement never depends on a judgment call.

### 2026-08-19

- `linda()` takes one-sided formula objects for `fixed_effects` and `random_effects`, not character strings.
  - Character values and two-sided formulas are rejected: LinDA supplies the response, so a user-specified one would be ambiguous.
  - Formulas are the conventional R modeling interface, keep expressions and their environments, and avoid fragile string building and parsing. Same interface as `divnet_community_estimates()`.
  - Provenance records the evaluated formulas, like other evaluated arguments. (May need revisiting if provenance objects get too heavy.)

### 2026-08-21

- The constructor errors on any all-zero sample or feature (`micropraxis_assertion_error`, `data_type == "counts"` only). `filter_*`/`select_*` gained `drop_empty` (default `TRUE`), which also drops any sample/feature the filter leaves all-zero. This replaces the old warn-and-leave-it-broken behavior.
  - "No empty margins" is enforced in one place. Apart from grouping, `filter_*`/`select_*` are the only ways to subset an mpd, so if they never return an object that violates it, nothing downstream has to re-check.
  - Cascading doesn't violate explicit-over-implicit: it is a logical consequence of the filter the caller asked for (e.g. removing the only feature a sample had reads in), not a separate decision. A warning was worse on our own terms: easy to miss, unstructured, and absent from the audit trail.
  - The cascade reuses `do_filter_samples`/`do_filter_features`, so it gets the same consistency handling (dimnames, `sample_data`/taxonomy subsetting) as a normal filter.
  - One level of cascade is provably enough. Say removing features empties sample 1, and the cascade drops it. For that to empty a surviving feature N, N's only nonzero count would have to be in sample 1 -- but then sample 1 wasn't empty. So the cascade only removes entities whose nonzero counts all lay in the directly removed set, and dropping them can't empty anything that survived. The mirror call to the sibling `do_filter_*` with `drop_empty = FALSE` is therefore a self-check that should be unreachable; if it fires, the reasoning or the implementation has a bug.
  - By the same argument, the cascade alone can't remove every remaining sample or feature. If that happens, the direct filter (`where`/`keep`) caused it, and the direct filter's minimum-size validation is what should catch it.
  - Provenance records `drop_empty`, but not which samples/features were cascade-dropped. That's planned, and should land before leaning on "more auditable than a warning", since the trail currently says cascading could have happened, not what it did.
  - `select_*` cascades like `filter_*`. Making it error instead was considered (an explicit selection that empties a margin is more likely a mistake), but rejected for API coherence; `drop_empty = FALSE` gives the strict behavior.
  - `all_zeroish()` treats `FALSE`/`"0"` as zero (via `as.numeric()` + `all.equal()` tolerance), treats `NA` as non-zero (a margin with an `NA` isn't asserted empty), and rejects factors (`as.numeric()` gives the level code, so `factor("0")` must not count as zero).
  - Only counts are checked; proportions and CLR data need more thought.

### 2026-08-24

- `is_*` predicates omit the `micropraxis_` class prefix (`is_alpha`, `is_quantified_alpha`, not `is_micropraxis_alpha`).
  - The prefix only prevents S3 class-name collisions across packages. It isn't domain vocabulary, and `micropraxis::is_alpha` already disambiguates.
  - The package-wide check stays `is_micropraxis()`, where "micropraxis" is the term itself, not a prefix.

### 2026-11-15

- `micropraxis()` gained `drop_empty_samples` and `drop_empty_features` (both default `FALSE`), so count tables with all-zero margins can be constructed at all.
  - The constructor enforces "no empty margins" (2026-08-21) and is the only way to build an mpd. Without an opt-in, such a table can't enter micropraxis unless the user edits it first, outside the provenance chain.
  - Two arguments, because the consequences differ: dropping samples removes observations (and `sample_data` rows); dropping features removes taxa (and taxonomy rows). An empty margin the user didn't opt in to dropping still errors.
  - Default `FALSE`, unlike `drop_empty = TRUE` in the filters. There, the cascade follows from a filter the caller asked for; in the constructor nothing was asked, so dropping would be a decision made for the user. The error names the arguments to pass.
  - No cascade needed: in a raw table, removing all-zero rows can't change any column sum and vice versa, so both sets are computed from the original table and removed in one pass. (The 2026-08-21 one-level argument doesn't come into play.)
  - Minimum-size checks (at least two features, at least one sample) apply after dropping. The early check on raw input stays as a fast failure, since dropping only shrinks the table. If the drop is what leaves too few, the error says so instead of reporting a bare size violation on data that looked big enough.
  - `sample_data` and taxonomy are subset with the counts.
  - The subsetting step (counts, `sample_data`, taxonomy, stored IDs) was extracted from `do_filter_samples`/`do_filter_features` into one internal helper with no validation or policy, giving the consistency logic one home now that the constructor also needs it. The filters keep their own argument checks and cascade policy.
  - Provenance records both flags and the original pre-drop inputs, so the recorded call reproduces the object. Which samples/features were dropped isn't recorded yet; this is the same deferral as for the filters (2026-08-21), and both should land together. Open point: `args` holds evaluated call arguments, and `"compact"`/`"full"` print each as an argument, so derived output like dropped IDs probably needs its own field on the step.
  - The constructor only builds counts, so only counts are covered; proportions and CLR remain open (2026-08-21).

### 2026-11-23

- Versioning policy adopted. Rules: [VERSIONING.md](./VERSIONING.md). User-facing explanation: the `reproducibility_versioning` vignette. Reasoning: below.
  - Version numbers signal the cost of updating. Any change to results for the same inputs and seed is a major bump, including bug fixes and method corrections. Major bumps are cheap, so the strictness costs little: a pinned analysis never changes silently, and an unpinned one is warned by the version number.
  - Variances and standard errors count as uncertainty estimates under the evidence rule, alongside test statistics, p-values, and intervals: they exist to be turned into intervals or fed into downstream tests, so an unvalidated variance is an unvalidated interval in waiting.
  - No experimental exemption: exported means stable. An exemption would break the promise that a minor update can't change code or results, and would need a promote-or-remove deadline on top. Unproven code (unvalidated error rates or uncertainty estimates, unsettled interfaces) lives on per-feature `experimental-<feature>` branches, in its own files. The branches don't have to track `main`, because some work is parked until it can be resumed, and separate files keep promotion (moving code into `main`, a minor bump) a file-level job. Cost: interface review happens before promotion, not after, and a long-parked branch may need rebuilding on a newer `main`.
  - No `0.y.z` phase. The repo goes public at `1.0.0.9000`, and `1.0.0` is tagged before any manuscript submission. Everything exported at `1.0.0` is a commitment, so the exported surface gets reviewed against the promotion criteria before a new tag.
  - Defunct stubs are kept indefinitely, on one help page. Users who pin and skip majors are the ones who most need the removal message, and a stub costs a few lines. A name can be reused only in a major release, with a `NEWS.md` entry.
  - "Same results" covers what micropraxis computes, not the environment. Compiled code, BLAS/LAPACK, OS, and R version all may shift numerical output (e.g., some `linda` tests already need `tolerance = 1e-5`), so no fixed tolerance can be promised.
    - Environment held fixed: a new version of micropraxis won't intentionally change the algorithm, defaults, input handling, or random-number use without a corresponding major bump.
    - Across environments: best effort. Structure and random-number use are exact; numbers are compared at each reference test's tolerance (the tightest that is stable across CI platforms).
    - A deliberate change to what is computed is major even if it stays within tolerance.
  - Raising the minimum R version is minor: installation fails loudly, and no results change silently.
  - Public fields sit behind an allowlist (unknown names error with a suggestion; integer indexing and assignment error), so internals can change without a version bump. Integer indexing errors because positions shift when fields change.
- Unexported all `is_*` predicates (22: 15 class predicates, 7 condition predicates). Class names, tested with `inherits()`, are the public type contract instead. Supersedes the 2026-08-24 naming entry.
  - The class names were already public: S3 methods (`print.micropraxis_alpha`), `tryCatch(micropraxis_state_error = )` handlers, and `expect_error(class = )` all need the string. Exporting a predicate per class committed to two names for one fact.
  - Predicates were added because class names were hard to remember. `?micropraxis_classes` and `?micropraxis_conditions` now solve that by listing every class vector, what creates it, and (for conditions) the structured fields.
  - Before 1.0.0 the costs are asymmetric: unexporting now is free, while re-exporting later is additive (minor). Removing after 1.0.0 would need a major bump and a defunct stub.
  - `is_mpd`, `is_state`, `is_provenance` and `is_micropraxis` stay as unexported helpers, since package code uses them. The rest were deleted, along with `test-predicates.R`, which only tested `inherits()` on hand-built objects.
  - Kept the `micropraxis_` prefix on class names. Unprefixed names like `alpha` or `pca` risk silent mis-dispatch with other packages, and the class attribute is stored in saved objects, so a rename after 1.0.0 would break dispatch on every saved object.
- Condition classes no longer end in `micropraxis`.
  - With it, `inherits(e, "micropraxis")` was `TRUE` for a caught error, so the package guard (and `is_micropraxis()`) matched conditions as well as data and result objects. `micropraxis_error`, `micropraxis_warning` and `micropraxis_message` are the condition roots.
  - It also sat after `condition`, which by convention is the last class of a condition.
- Renamed the main data class from `micropraxis_mpd` to `micropraxis_dataset`, along with its internal helpers (`new_dataset()`, `validate_dataset()`, `audit_dataset()`, `subset_dataset()`, `is_dataset()`, `check_dataset_fields()`).
  - "mpd" abbreviated "micropraxis data", so it named only the package, and users met it in the print header, help text, and dispatch errors. "Dataset" says what the object is: a sample-by-feature table bundled with the sample data, taxonomy, state, and provenance that describe it. `micropraxis()` creates a micropraxis dataset.
  - Rejected `counts` and `table` (too narrow: after `clr()` it holds neither counts nor only a table), `community` (would read as the observed counterpart of `micropraxis_community_estimates`), `experiment` (implies a design structure the object doesn't have), and `data` (too vague, and overloaded in R).
  - Done before 1.0.0 because the class attribute is stored in saved objects, so a later rename would break dispatch on them. No bundled data or test fixtures store the class.
  - Earlier entries still say "mpd"; they record what was true at the time. Test-local variables named `mpd` keep their name.

### 2026-11-24

- Saved objects are checked against the running major version (rule: VERSIONING.md, Saved objects). Every object is stamped with the major version that created it, and every provenance step records the full version that ran it.
  - Two records, because they answer different questions. The stamp answers "can this code read this object?"; the step version answers "what exactly ran this step?", for the audit trail and "Known issues in earlier versions" lookups.
  - The stamp is the major only. Objects from another major are refused before any transform sees them, so a stamp copied forward through transforms is always accurate and nothing is ever re-stamped. The full version per step is written once by the code that ran it and is never wrong afterwards, so neither record needs keeping in sync.
  - The stamp is an attribute (`micropraxis_major_version`), not a field. VERSIONING.md already puts `attr()` outside the public interface, so the stamp is internal by definition, and it stays out of the planned public-field allowlist and `.DollarNames`.
  - Rejection goes both ways. An object from a newer major can have a structure the running code doesn't know, just as one from an older major can.
  - Every exported entry point stops, including `print`, `provenance()`, the accessors, and the exported `add_step()`/`append_step()`. One rule avoids deciding function by function what may continue across majors. Selective compatibility can come later. `$`/`[[` reads aren't checked: internal code reads fields constantly. Only the top-level object is checked; nested state and provenance were created in the same call.
  - Every constructor goes through `new_micropraxis_object()`, which appends the root class and sets the stamp, and `audit_*` raises an internal error on a missing or different stamp. A constructor that bypasses the base is a package bug, so it is caught as one.
  - Validators check the version before the fields. Another major's object may have a different structure, and a field error would hide the real cause.
  - `micropraxis_version()` is the only place the version is read, so tests can mock it. Each check calls `packageVersion()`, about 0.4 ms. Not cached for now; caching would go behind the same helper.
  - Development builds (`x.y.z.9000`) still stamp the old major, even if they already contain the next major's breaking changes. Development versions get no compatibility guarantee. Turning the check off in development builds was rejected: tests and CI run on development builds and would never exercise the real check, users installing from GitHub would lose the protection, and it wouldn't help an object made by a development build and used with a release. If that case ever matters, the per-step versions show which steps a development build ran, so a release could warn about them.
- `read_provenance()` reads provenance from objects of any major version, best effort (rule: VERSIONING.md, Saved objects). It is the one exception to refusing other majors, since seeing how an object was made is what you need to rebuild it.
  - A separate function rather than a looser `provenance()`. Dispatch on a foreign object's class can fail (the class may have been renamed), class methods assume the current structure, and `provenance()` returns a live object. `read_provenance()` has only a default method, reads through `unclass()`, and returns a plain data frame.
  - Readers are per provenance layout, and `provenance_readers` maps each major to one. So the layout can still change in a major, by adding a reader, instead of being frozen.
  - The reader is chosen from the object's stamp. Trying readers until one succeeds was rejected: a reader can succeed on the wrong layout and return wrong steps without an error.
  - A major with no reader (one newer than the running code, or an unstamped object) gets the layout 1 reader as a guess, flagged in the warning. If that fails too, it is the usual version error, minus the suggestion to use `read_provenance()`.
  - One fixture per major, made once and never regenerated, since it stands for what that major wrote. Unlike the earlier "no test fixtures store the class", it stores class names on purpose: they are part of what it tests.
- The running version is read from the loaded namespace (`getNamespaceVersion()`), not from disk (`packageVersion()`).
  - The stamp must describe the code that is running. `packageVersion()` reads the installed files, which differ from the loaded code after a reinstall in a running session, so objects could be stamped with a major their code doesn't have. That session is unsupported and usually broken in other ways; the change only keeps the stamp honest in it.
  - It is also should be faster than the check of `packageVersion()`, since it reads a value stored at load time, so no cache is needed. A cache was rejected: top-level caching captures the version at install time, and caching outside `micropraxis_version()` would let mocked versions leak between tests.
