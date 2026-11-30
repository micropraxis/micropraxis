# Moving Pictures (Full)

https://qiita.ucsd.edu/study/description/550

https://qiita.ucsd.edu/download_study_bioms/550

Downloaded Aug 10, 2026

Copy all relevant from `study_550_081026-161812/BIOM/127152` to here.

Convert biom to TSV

```
biom convert -i reference-hit.biom -o reference-hit.tsv --to-tsv
```

Then manually adjust the header.

The sample data: 550_20230206-101822.txt is downloaded from here: https://qiita.ucsd.edu/download/2250796.

## Build the dataset

This dataset is not bundled with the package. Build it with

```sh
just generate_moving_pictures_full_data
```

which saves `moving_pictures_full.rds` (gitignored) in this directory. Load it
with `readRDS()`.