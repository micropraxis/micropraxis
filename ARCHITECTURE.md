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
