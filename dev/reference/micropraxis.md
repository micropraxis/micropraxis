# Constructor for micropraxis datasets.

Creates a validated micropraxis dataset. `counts` must have row names
(sample IDs) and column names (feature IDs). If supplied, `sample_data`
must describe the same samples as are present in `counts`. The rows of
`sample_data` will be reordered, with a message, to match the ordering
in `counts`. The `taxonomy` data is handled the same way: its row names
(feature IDs) must match the column names of `counts`, and its rows will
be reordered, with a message, when necessary to match the order in
`counts`.

## Usage

``` r
micropraxis(
  counts,
  sample_data = NULL,
  taxonomy = NULL,
  unassigned_taxonomy_labels = c("", "NA"),
  drop_empty_samples = FALSE,
  drop_empty_features = FALSE
)
```

## Arguments

- counts:

  A numeric matrix (samples x features) or a data frame that can be
  coerced to one. Row names are treated as sample IDs; column names as
  feature IDs. Values must be finite and non-negative. They need not be
  whole numbers, so counts that have already had zeros replaced are
  accepted.

- sample_data:

  A data frame with one row per sample, or `NULL`. It may have no
  columns. When `NULL`, a data frame with no columns is created, with
  the sample IDs as row names.

- taxonomy:

  A data frame or character matrix with one row per feature and one
  column per taxonomy level, or `NULL`. Row names are the feature IDs
  and must match the column names of `counts`; rows will be reordered to
  match the order of the `counts` table, with a message, when necessary.
  Column names (the taxonomy levels) are required and must be unique.
  `NA` entries mean no assignment was made at that level; see
  `unassigned_taxonomy_labels`.

- unassigned_taxonomy_labels:

  A character vector of taxonomy entries that mean no assignment was
  made at that level. Entries of `taxonomy` that exactly match one of
  these (case-sensitive, whole entry) are replaced by `NA`. The default,
  `c("", "NA")`, covers empty strings and the text `"NA"`. Use
  `character(0)` to keep every entry as written. Taxonomies from other
  tools often use other placeholders, which you can add here, for
  example:

  - Case or spelling variants such as `"na"`, `"N/A"`, or `"none"`.

  - Classifier labels for unclassified features such as `"Unassigned"`
    (QIIME 2) or `"unclassified"`.

  - Empty rank prefixes such as `"g__"` or `"s__"` (Greengenes). A
    warning is given when entries like these are present but not listed,
    since otherwise `"g__"` would be kept as the name of a genus.

  Only exact matches are replaced. Labels that carry information about
  the parent, such as `"unclassified_Bacillota"` or
  `"uncultured bacterium"`, are kept as names unless you list them. They
  need not be listed for
  [`group_features_by_taxonomy()`](https://micropraxis.github.io/micropraxis/dev/reference/group_features_by_taxonomy.md)
  to keep features with different parents apart, since it groups by the
  full path from the top level.

- drop_empty_samples:

  Whether to drop samples whose counts are all zero, along with their
  `sample_data` rows. The default is `FALSE`, meaning you must
  deliberately choose to drop them. An error naming this argument is
  raised if all-zero samples are present otherwise. Independent of
  `drop_empty_features`. The requirement of at least one sample is
  checked after dropping.

- drop_empty_features:

  Whether to drop features whose counts are all zero, along with their
  taxonomy rows. The default is `FALSE`, meaning you must deliberately
  choose to drop them. An error naming this argument is raised if
  all-zero features are present otherwise. Independent of
  `drop_empty_samples`. The requirement of at least two features is
  checked after dropping.

## Value

An object of class `c("micropraxis_dataset", "micropraxis")` (see
[micropraxis_classes](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis_classes.md)),
a list with these fields:

- `counts`:

  A numeric matrix (storage mode double) with one row per sample and one
  column per feature. Row names are the sample IDs and column names the
  feature IDs. It holds the data in its current form and keeps the name
  `counts` throughout: counts, or after
  [`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md)
  the CLR-transformed counts.
  [`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md)
  shows whether
  [`clr()`](https://micropraxis.github.io/micropraxis/dev/reference/clr.md)
  was applied.

- `sample_data`:

  A data frame with one row per sample, in the same order as the rows of
  `counts`, with the sample IDs as row names. It is always a data frame,
  with no columns when `sample_data` is `NULL`.

- `taxonomy`:

  The taxonomy table as a character matrix, with one row per feature, in
  the same order as the columns of `counts`, the feature IDs as row
  names, and one column per taxonomy level. Entries matching
  `unassigned_taxonomy_labels` are `NA`. `NULL` when no taxonomy was
  supplied.

The sample and feature IDs and provenance are available with
[`sample_ids()`](https://micropraxis.github.io/micropraxis/dev/reference/sample_ids.md),
[`feature_ids()`](https://micropraxis.github.io/micropraxis/dev/reference/feature_ids.md),
and
[`provenance()`](https://micropraxis.github.io/micropraxis/dev/reference/provenance.md).

## Details

Dropped samples and features are not yet listed in provenance, but the
recorded call and the original (pre-drop) inputs are.
