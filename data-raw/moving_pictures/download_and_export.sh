#!/usr/bin/env sh
# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

set -eux

# -- Setup -------------------------------------------------------------------

if [ "$(basename "$(pwd)")" != "moving_pictures" ]; then
  mkdir -p data-raw/moving_pictures
  cd data-raw/moving_pictures/
fi

TABLE_QZA=table.qza
TABLE_TSV=table.tsv

ROOTED_TREE_QZA=rooted-tree.qza
ROOTED_TREE_NWK=rooted_tree.nwk

SAMPLE_METADATA_TSV=sample_metadata.tsv

TAXONOMY_QZA=taxonomy.qza
TAXONOMY_TSV=taxonomy.tsv

# -- Download sample metadata ------------------------------------------------

# Download the file, remove the 2nd line (qiime types), and convert the
# kebab-case field names to PascalCase.
wget -qO- "https://moving-pictures-tutorial.readthedocs.io/en/2026.4/data/moving-pictures/sample-metadata.tsv" \
  | sed '2d' \
  | awk 'BEGIN{FS=OFS="\t"} NR==1{
      for(i=1; i<=NF; i++){
          n=split($i, w, "-"); $i=""
          for(j=1; j<=n; j++) $i = $i toupper(substr(w[j],1,1)) substr(w[j],2)
      }
  } 1' \
  > "$SAMPLE_METADATA_TSV"

# -- Download & export feature table -----------------------------------------

TMPDIR=$(mktemp -d)

wget -O "$TABLE_QZA" \
  "https://moving-pictures-tutorial.readthedocs.io/en/2026.4/data/moving-pictures/table.qza"

qiime tools export \
  --input-path "$TABLE_QZA" \
  --output-path "$TMPDIR"

biom convert \
  -i "$TMPDIR/feature-table.biom" \
  -o "$TABLE_TSV" \
  --to-tsv

# Delete line 1, then replace the first field name.
# Use an explicit tmp file so it works with BSD and GNU sed.
sed -e '1d' -e 's/#OTU ID/FeatureID/' "$TABLE_TSV" > "${TABLE_TSV}.tmp" \
  && mv "${TABLE_TSV}.tmp" "$TABLE_TSV"

rm -rf "$TMPDIR"

# -- Download & export rooted tree -------------------------------------------

TMPDIR=$(mktemp -d)

wget -O "$ROOTED_TREE_QZA" \
  "https://moving-pictures-tutorial.readthedocs.io/en/2026.4/data/moving-pictures/rooted-tree.qza"

qiime tools export \
  --input-path "$ROOTED_TREE_QZA" \
  --output-path "$TMPDIR"

cp "$TMPDIR/tree.nwk" "$ROOTED_TREE_NWK"

rm -rf "$TMPDIR"

# -- Download & export taxonomy ----------------------------------------------

TMPDIR=$(mktemp -d)

wget -O "$TAXONOMY_QZA" \
  "https://moving-pictures-tutorial.readthedocs.io/en/2026.4/data/moving-pictures/taxonomy.qza"

qiime tools export \
  --input-path "$TAXONOMY_QZA" \
  --output-path "$TMPDIR"

cp "$TMPDIR/taxonomy.tsv" "$TAXONOMY_TSV"

sed -e 's/Feature ID/FeatureID/' "$TMPDIR/taxonomy.tsv" > "$TAXONOMY_TSV"

rm -rf "$TMPDIR"
