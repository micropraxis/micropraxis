# Architecture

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

- `print.micropraxis_provenance()` gained two orthogonal arguments instead of
  a single combined "mode" enum: `method` (`"pipeline"` vs `"steps"`) picks the
  overall layout, and `argument_style` (`"call"`, `"compact"`, `"full"`) picks
  how each step's arguments are rendered.
  - Users want different levels of detail depending on context: "what code
    produced this" (arguments shown as originally written, e.g. a matrix
    shown as the variable name `counts`), "what did I actually pass" as a
    quick glance (each argument summarized, e.g. `<10 x 5 matrix>`), or the
    full evaluated values (e.g. actually seeing the matrix contents).
  - These two axes are independent of each other (any layout can be combined
    with any argument rendering), so a single combined enum would have forced
    a combinatorial set of magic strings (`"steps_full"`,
    `"pipeline_compact"`, ...) that would only grow as more combinations were
    added. Two `match.arg()`-validated arguments keep each axis independently
    documented, tested, and extensible.
  - `argument_style = "call"` renders from the recorded (unevaluated) call
    object, while `"compact"` and `"full"` render from the recorded
    (evaluated) argument values instead. These are two different fields on
    each provenance entry (`entry$call` vs `entry$args`); `"call"` is the only
    style that can show original variable names, since evaluated values have
    already lost that information.
  - `argument_style = "full"` performs no truncation of large values (e.g. a
    large count matrix will be dumped in full). This can produce very long
    console output, which is an accepted tradeoff for now; a "write
    provenance to file" helper may be worth adding later for that case rather
    than trying to truncate `"full"` output.
  - The numbered `"steps"` layout is implemented as its own function
    (`format_provenance_steps()`) rather than a branch inside
    `format_provenance()`'s pipeline renderer, specifically so that per-step
    metadata (e.g. citations for algorithms like `linda` or `permanova`) can
    be appended to each numbered block later without reworking the pipeline
    layout or this function's signature. That citation mechanism itself is
    not yet implemented.
