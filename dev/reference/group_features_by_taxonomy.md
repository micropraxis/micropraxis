# Group features by taxonomy

Group features by taxonomy

## Usage

``` r
group_features_by_taxonomy(x, level)

# Default S3 method
group_features_by_taxonomy(x, level)

# S3 method for class 'micropraxis_dataset'
group_features_by_taxonomy(x, level)
```

## Arguments

- x:

  A `micropraxis` object.

- level:

  The taxonomy level to group by, a single column name of the taxonomy.

## Value

A `micropraxis` object with features grouped by taxonomy.

## Details

At least two groups must remain, so an error is raised if every feature
shares the same path down to `level`.

Features are grouped by their full taxonomy path from the first level
down to `level`, not by the name at `level` alone. A name that appears
under different parents, such as a genus name shared by two phyla,
therefore gives separate groups.

Each group's feature ID is its path joined with `;`, for example
`"Bacteria;Bacteroidota;Bacteroides"`. Names in the levels being grouped
must therefore not contain `;`; an error is raised if they do. Levels
below `level` are dropped and are not checked.

`NA` entries mean no assignment was made at that level (see the
`unassigned_taxonomy_labels` argument of
[`micropraxis()`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis.md)).
They are grouped like any other value along the path, so `NA` under
different parents gives different groups, and features are never dropped
for being unassigned. In the feature IDs `NA` is written as `NA` (for
example `"Bacteria;Bacillota;NA"`); the grouped taxonomy keeps it as
`NA`. An error is raised if the levels being grouped contain both `NA`
and the text `"NA"`, since the two would be merged.
