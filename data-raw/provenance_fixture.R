# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Saves a small object made by the running major version of micropraxis to
# tests/testthat/fixtures/provenance/major_<N>.rds, so the read_provenance()
# tests can check that each major version's saved objects stay readable after
# later majors change how provenance is stored. Run it (`just
# generate_provenance_fixture`) once per major version, when that major is
# released.
#
# A fixture stands for what that major version actually wrote, so it is never
# regenerated: the script refuses to overwrite one. For the same reason it is
# not part of `just generate_all_data`.

pkgload::load_all(quiet = TRUE)

major <- micropraxis_major_version()

path <- file.path(
  "tests",
  "testthat",
  "fixtures",
  "provenance",
  sprintf("major_%d.rds", major)
)

if (file.exists(path)) {
  stop(
    path,
    " already exists. Fixtures stand for what a major version wrote, so ",
    "they are never regenerated."
  )
}

counts <- matrix(
  c(10, 0, 5, 3, 8, 1),
  nrow = 2,
  dimnames = list(
    c("sample_1", "sample_2"),
    c("asv_1", "asv_2", "asv_3")
  )
)

# A transform and a result, so the provenance has more than one step and ends on
# a result rather than a dataset.
x <- micropraxis(counts = counts) |>
  filter_features(where = c(TRUE, TRUE, FALSE)) |>
  shannon(log_base = 2)

dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
saveRDS(x, path)
