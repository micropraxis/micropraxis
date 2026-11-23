# Architecture

This is a decision log: the reasoning behind changes, and what changed, in the order it happened. It is not a statement of current rules -- for those, see [AGENTS.md](./AGENTS.md), which is the source of truth for code style, file organization, testing, and documentation conventions, and [VERSIONING.md](./VERSIONING.md), which is the source of truth for versioning and release rules. Entries here may reference a rule without restating it.

## Decision Log

### 2026-07-21

- Split `filter_*` (logical vector/predicate) and `select_*` (character ID or integer index) into two separate verbs rather than using the `where` parameter of `filter` for all input types.
  - `select` functions normalize the input and delegate to `filter` functions.
    - The existing `filter` functions have a bunch of edge-case handling already.
    - Calling directly into the public `filter` functions might make provenance tracking tricky, given that there would be extra entries in the provenance tracker. Not sure the best approach here.
  - `select` only uses indices or feature IDs / sample IDs, no taxonomy or anything else
  - Rationale:
    - Different claims about provenance
    - "Filters" are recomputable; running against new data can give a different subset of features/samples/etc.
    - "Selections" are always the same: selecting features A, C, D always gives the same same of features. Also, they represent something different, like "we want these features because we know something about the result or the system" vs a filter, which signals more like, "drop any features that don't have enough observations".

### 2026-07-23

- `divnet_community_estimates` does not group samples by the grouping variable in the formula
  - Seeing a bunch of samples with the same values can be confusing for new users, so I originally thought to group them in the `community_estimates` object.
  - The user probably does want to display the groups rather than the samples.
    - If we group the outputs, we have to group the sample data, change the IDs, provide a mapping of which samples are in the groups, etc.
    - I think it's actually _more_ confusing as a user to wonder about why my `sample_data` is now grouped.
    - We could add another field for the grouped stuff, but that does make it more complex.
    - And what about complicated formulas?
  - Downstream micropraxis functions can handle it properly, so in practice it shouldn't be too much of an issue.

### 2026-07-28

- `print.micropraxis_provenance()` gained two orthogonal arguments instead of a single combined "mode" enum: `method` (`"pipeline"` vs `"steps"`) picks the overall layout, and `argument_style` (`"call"`, `"compact"`, `"full"`) picks how each step's arguments are rendered.
  - These two axes are independent (any layout can combine with any argument rendering), so a single enum would have forced a combinatorial set of magic strings (`"steps_full"`, `"pipeline_compact"`, ...) that would only grow as more combinations were added.
  - `argument_style = "call"` is the only style that can show original variable names (e.g. `counts` instead of `<10 x 5 matrix>`), since it renders from the recorded but unevaluated call rather than the evaluated argument values.
  - `argument_style = "full"` performs no truncation, so large values (e.g. a big count matrix) are dumped in full. Accepted tradeoff for now; a "write provenance to file" helper may be worth adding later instead of truncating `"full"` output.

### 2026-07-29

- Added a citation-lookup mechanism so `print(provenance(x), method = "steps")` annotates each step with the literature it relies on.
  - `citations/*.bib` is the authoritative source: one file per provenance step, named after the step (e.g. `citations/linda.bib` matches `step = "linda"`), mirroring the existing 1:1 correspondence between step names and their implementing functions.
  - Citations are parsed at dev time (`data-raw/citations.R`, using `bibtex::read.bib()`) into lookup tables baked into `R/sysdata.rda`, rather than parsed at package load or written by hand as `bibentry` literals. This keeps `bibtex` out of the package's runtime dependencies (`data-raw/` is `.Rbuildignore`d) and makes annotating a provenance chain just a couple of lookups plus `format.bibentry()`.
  - `R/citations.R` exposes small unexported helpers rather than a public S3 generic; there's no user-facing object to dispatch on (the input is just a step name string), and the only current consumer is `format_provenance_steps()`. A public "give me all citations for this object" API was deferred until there's a concrete second use case.
  - There's no `show_citations` toggle: `method = "steps"` always shows citations for steps that have them, since there's no clear use case for wanting the numbered step layout without also seeing the literature each step relies on. The `"pipeline"` layout stays a bare `|>` chain and never shows citations, since it's meant as a compact, code-like rendering of the chain.

### 2026-08-03

- Removed `R/generics.R`; cross-class generics moved to one-file-per-generic (current rule: AGENTS.md, File Organization).
  - Accessor generics previously lived in `R/generics.R` with implementations scattered across each class's own file. That worked while each accessor had a single implementer, but broke down once generics gained multiple class methods that need to stay behaviourally consistent (same edge-case handling, same return type, same NA policy) -- at that point, understanding one method requires reading the others, which is the condition under which they belong together rather than split across files.
  - (Should be) applied retroactively to every cross-class generic, including ones with only one implementer so far, so file placement never depends on a judgment call about "is this worth its own file yet."

### 2026-08-19

- `linda()` accepts one-sided formula objects for `fixed_effects` and `random_effects` rather than character representations of formulas.
- Character values and two-sided formulas are rejected. LinDA supplies the model response, so allowing users to specify a response would be ambiguous.
- Formula objects provide the conventional R modeling interface, preserve expressions and their environments, and avoid fragile string construction and parsing. (This is also consistent with the formula interface used by `divnet_community_estimates()`.)
- Provenance records the evaluated formula objects, consistent with how other evaluated arguments are represented. (This may need to be adjusted in future updates if the provenance objects get too heavy.)

### 2026-08-21

- Constructor now hard-errors on any sample or feature with all-zero counts (`micropraxis_assertion_error`, `data_type == "counts"` only); `filter_*`/`select_*` gained a `drop_empty` argument (default `TRUE`) that cascades the removal of any sample/feature that filtering induces to all-zero, replacing the earlier warning-and-leave-it-broken behavior.
  - The invariant "no empty margins" now lives in exactly one place (the constructor) instead of being something every downstream algorithm has to re-check. `filter_*`/`select_*` are the only code paths that can produce a new `micropraxis_mpd` with a subset of features or samples (other than the grouping operations), so as long as they guarantee they never return an object violating the invariant, nothing else has to defend against it.
  - Cascading the drop is not a violation of the explicit-over-implicit philosophy: it's a necessary logical consequence of the filter the caller explicitly asked for (e.g. dropping the one feature a sample had reads in), not an independent silent decision made on the caller's behalf. A warning was strictly worse on our own terms anyway: easy to miss, unstructured, and not carried in the object's audit trail.
  - Implementation reuses `do_filter_samples`/`do_filter_features` for the cascade rather than hand-rolling a second removal path, so the cascade step gets the same internal-consistency handling (dimnames, sample_data/taxonomy subsetting, etc.) as a normal filter.
  - The cascade only ever recurses one level deep, and this is provably sufficient rather than an approximation. Proof: suppose removing features (say, feature 1) causes sample 1 to go empty, and the cascade then drops sample 1. For that cascade drop to _itself_ induce a second-round drop, some surviving feature N would need its only nonzero entry to be in sample 1, but that would mean sample 1 had a nonzero count in feature N and therefore wasn't actually empty after the original feature removal, contradicting the premise that it was dropped. So a feature can only be swept up by cascading if it was already entirely contained in the _originally removed_ features, and the removed and surviving sets are disjoint by construction. This means the mirror-call to the sibling `do_filter_*` with `drop_empty = FALSE` isn't just a safety net for an edge case we're choosing not to handle. Rather, it's a self-check that should be mathematically unreachable, so if it ever fires, it signals a bug in this reasoning or its implementation, not a legitimate data shape.
  - Removal of all features and samples (cascade removing every remaining sample or feature) can't arise from the cascade step itself, by the same argument: cascading only removes entities that were already fully explained by the direct filter's removals. If this happens, it can only be because the _direct_ filter (the `where`/`keep` the caller passed) already asked for something that would have caused it, which is covered by a property of whatever minimum-cardinality validation exists on that direct filter, not something the cascade logic needs to separately guard against.
  - `drop_empty` is recorded in provenance args, but _which_ samples/features were cascade-dropped is not yet recorded, only that cascading was permitted. This is planned but not yet implemented; it's worth landing before leaning too hard on the "cascade is more auditable than a warning" argument, since right now the audit trail says cascading _could_ have happened without saying what it did.
  - `select_*` and `filter_*` share cascade semantics rather than `select_*` being stricter. Considered making `select_*` error instead of cascade, on the idea that an explicit selection producing an empty margin is more likely a user mistake than an expected filtering side effect, but decided against it to keep the API coherent. `drop_empty = FALSE` is available for callers who want the stricter behavior explicitly.
  - Zero-ish comparison (`all_zeroish()`) treats `FALSE`/`"0"` as zero via `as.numeric()` + `all.equal()` tolerance, but treats `NA` as non-zero (a row/column with an `NA` isn't asserted empty) and rejects factors (numeric coercion of a factor gives the level code, not the label's value, so `factor("0")` must not be treated as zero).
  - Constructor check is scoped to `data_type == "counts"`; proportions and CLR data aren't covered. They require a bit more thought.

### 2026-08-24

- `is_*` predicate names omit the `micropraxis_` class prefix
  - Predicate function names use the bare domain term (`is_alpha`, `is_quantified_alpha`, etc.) rather than the internal class string (`is_micropraxis_alpha`), since the `micropraxis_` prefix exists only to prevent S3 class-name collisions across packages and is not part of the package's domain vocabulary.
  - Package-level namespacing (`micropraxis::is_alpha`) already disambiguates the function itself, so repeating the prefix in the name is redundant.
  - The package-wide base check remains is_micropraxis(), since "micropraxis" is the vocabulary term there rather than a prefix on one.

### 2026-11-15

- `micropraxis()` gained `drop_empty_samples` and `drop_empty_features` (both default `FALSE`), so that count tables with all-zero margins can be constructed at all.
  - The 2026-08-21 invariant ("no empty margins") is enforced by the constructor, and the constructor is the only way to create an mpd. Without an opt-in, a table with an empty sample or feature cannot be represented in micropraxis unless the user edits it beforehand, and that edit happens outside the provenance chain.
  - Two arguments rather than one, because the consequences differ: dropping samples removes observations (and their `sample_data` rows), while dropping features removes taxa (and their taxonomy rows). Opting in to one does not opt in to the other; an empty margin the user did not opt in to dropping is still an error.
  - The default is `FALSE`, the opposite of `filter_*`/`select_*` (`drop_empty = TRUE`). The cascade in the filters is a logical consequence of a filter the caller explicitly asked for. In the constructor there is no such request, so dropping would be an independent decision made on the user's behalf. The constructor should make the user choose actively, so the error names the arguments to pass.
  - No cascade or recursion is needed. In a raw table the all-zero rows and all-zero columns are independent: removing all-zero rows cannot change any column sum, and vice versa. Both sets are computed from the original table and removed in a single pass, in either order. (The k-core argument from 2026-08-21 does not come into play.)
  - Minimum-size checks (at least two features, at least one sample) apply to the table _after_ dropping. The early check on the raw input stays valid as a fast failure, since dropping can only shrink the table. When the drop is what leaves too few samples or features, the error says so, rather than reporting a bare size violation for data that looked large enough as supplied.
  - `sample_data` and taxonomy are subset together with the counts so no rows for dropped samples or features remain.
  - The subsetting step (counts, `sample_data`, taxonomy, and stored IDs kept in sync) was extracted from `do_filter_samples`/`do_filter_features` into one internal helper with no validation and no policy. With the constructor as a second consumer, this gives the "keep everything consistent" logic one home. The filters keep their own argument checking and cascade policy.
  - Provenance records the two flags together with the original, pre-drop inputs, so the recorded call reproduces the object. _Which_ samples/features were dropped is not recorded yet. This is the same deferral as for `filter_*`/`select_*` (2026-08-21) and should land for the constructor and the filters together. One open design point for that work: provenance `args` currently hold evaluated call arguments, and `"compact"`/`"full"` printing renders each of them as an argument, so derived output such as dropped IDs probably needs its own field on the step rather than a place in `args`.
  - The constructor currently only builds count data, so these arguments only apply to counts. Proportions and CLR data remain uncovered, as noted on 2026-08-21.

### 2026-11-23

- Versioning policy settled. Rules: [VERSIONING.md](./VERSIONING.md). User-facing explanation: the `reproducibility` vignette. Reasoning: below.
  - Version numbers signal the cost of updating. Any change to results for the same inputs and seed is a major bump, including bug fixes and method corrections. Major bumps are cheap, so the strictness costs little: a pinned analysis never changes silently, and an unpinned one is warned by the version number.
  - No experimental exemption: exported means stable. An exemption would break the promise that a minor update can't change code or results, and would need a promote-or-remove deadline on top. Unproven code (unvalidated error rates, unsettled interfaces) lives on the `experimental` branch; promotion is a merge to `main` with a minor bump. Cost: interface review happens before the merge, not after.
  - No `0.y.z` phase. The repo goes public at `1.0.0.9000`, and `1.0.0` is tagged before paper submission. Everything exported at `1.0.0` is a commitment, so the exported surface gets reviewed against the promotion criteria before a new tag.
  - Defunct stubs are kept indefinitely, on one help page. Users who pin and skip majors are the ones who most need the removal message, and a stub costs a few lines. A name can be reused only in a major release, with a `NEWS.md` entry.
  - "Same results" covers what micropraxis computes, not the environment. Compiled code, BLAS/LAPACK, OS, and R version all may shift numerical output (e.g., some `linda` tests already need `tolerance = 1e-5`), so no fixed tolerance can be promised.
    - Environment held fixed: a new version of micropraxis won't intentionally change the algorithm, defaults, input handling, or random-number use without a corresponding major bump.
    - Across environments: best effort. Structure and random-number use are exact; numbers are compared at each reference test's tolerance (the tightest that is stable across CI platforms).
    - A deliberate change to what is computed is major even if it stays within tolerance.
  - Raising the minimum R version is minor: installation fails loudly, and no results change silently.
  - Public fields sit behind an allowlist (unknown names error with a suggestion; integer indexing and assignment error), so internals can change without a version bump. Integer indexing errors because positions shift when fields change.
  - Deferred: coordinating breaking releases with reverse dependencies, until one exists.
