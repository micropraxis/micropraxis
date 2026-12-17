# Moving Pictures Data

A dataset containing the ASV table, sample data, and taxonomy from the
QIIME 2 "Moving Pictures" tutorial: 34 16S samples from the gut, tongue,
and left and right palms of two people, collected over 24 weeks.

## Usage

``` r
moving_pictures
```

## Format

A list with three fields:

- `counts`:

  A numeric matrix of read counts with 34 samples (rows) and 770 ASVs
  (columns). Row names are the sample IDs and column names the feature
  IDs.

- `sample_data`:

  A data frame with one row per sample, in the same order as the rows of
  `counts`, with the sample IDs as row names, and columns:

  `body_site`

  :   Where the sample was taken: `"Gut"`, `"Tongue"`, `"LeftPalm"`, or
      `"RightPalm"`. The source writes these as `"gut"`, `"tongue"`,
      `"left palm"`, and `"right palm"`.

  `subject`

  :   The person sampled: `"A"` or `"B"`, which are `"subject-1"` and
      `"subject-2"` in the source.

  `days_since_experiment_start`

  :   Days from the start of the study to collection, from 0 to 168.

- `taxonomy`:

  A data frame with one row per feature, in the same order as the
  columns of `counts`, with the feature IDs as row names, and columns
  `domain`, `phylum`, `class`, `order`, `family`, `genus`, and
  `species`. Ranks the classifier left unassigned are `NA`, including
  ranks the source wrote as an empty prefix such as `g__`, and rank
  prefixes are removed from the names. The source taxonomy (Greengenes)
  calls the top rank kingdom; it is named `domain` here.

## Source

<https://amplicon-docs.qiime2.org/en/stable/tutorials/moving-pictures/>

## Details

The tutorial data is a subset of the full study by Caporaso et al.
Feature IDs are the hashes QIIME 2 assigns to ASVs.

The fields are named after the arguments of
[`micropraxis()`](https://micropraxis.github.io/micropraxis/dev/reference/micropraxis.md),
so the list can be passed straight to it with
`do.call(micropraxis, moving_pictures)`.

Categorical values in `sample_data` are recoded from the source to
PascalCase, so that model term names, which R builds by pasting the
level onto the variable name, are readable: `body_siteLeftPalm` rather
than `` `body_siteleft palm` ``.

## References

Caporaso, J. G., Lauber, C. L., Costello, E. K., et al. (2011). "Moving
pictures of the human microbiome". Genome Biology, 12(5), R50.
[doi:10.1186/gb-2011-12-5-r50](https://doi.org/10.1186/gb-2011-12-5-r50)

## Examples

``` r
x <- do.call(micropraxis, moving_pictures)
x
#> A micropraxis dataset:
#>      count data -- 34 samples, 770 features
#>     sample data -- 3 variables
#>   taxonomy data -- present
```
