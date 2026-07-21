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
