# /// script
# requires-python = ">=3.10"
# dependencies = ["scikit-bio==0.7.4"]
#
# [tool.uv]
# exclude-newer = "2026-11-30T00:00:00Z"
# ///

# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Computes the scikit-bio results that permanova() and permdisp() are checked
# against, and writes them, with the input they were computed from, to
# tests/testthat/fixtures/scikit_bio/. Run it with
# `just generate_scikit_bio_oracle`.
#
# Only the observed statistics are written. They involve no randomness, so they
# can be compared exactly. The p-values depend on each tool's random number
# generator, so they cannot.
#
# The script starts from counts and does its own CLR and Euclidean distances, so
# the tests check the whole path from counts to statistic, not only the last
# step.

from pathlib import Path

import numpy as np
import pandas as pd
from scipy.spatial.distance import pdist, squareform
from scipy.stats import f_oneway
from skbio import DistanceMatrix
from skbio.stats.composition import clr
from skbio.stats.distance import permanova, permdisp
from skbio.stats.ordination import pcoa

output_directory = (
    Path(__file__).resolve().parents[2]
    / "tests"
    / "testthat"
    / "fixtures"
    / "scikit_bio"
)

sample_ids = [f"sample_{i:02d}" for i in range(1, 13)]
feature_ids = [f"asv_{i}" for i in range(1, 7)]

# No zeros, so the CLR needs no zero replacement, which the two packages would
# otherwise have to do identically.
counts = pd.DataFrame(
    [
        [52, 13, 7, 88, 21, 5],
        [47, 18, 9, 95, 17, 4],
        [60, 11, 6, 79, 25, 8],
        [55, 15, 12, 84, 19, 6],
        [12, 45, 33, 20, 61, 14],
        [30, 22, 41, 9, 70, 25],
        [8, 60, 28, 35, 44, 10],
        [25, 38, 19, 14, 82, 31],
        [70, 9, 50, 5, 15, 40],
        [66, 12, 47, 7, 18, 36],
        [74, 10, 55, 6, 13, 44],
        [61, 14, 43, 8, 20, 38],
    ],
    index=sample_ids,
    columns=feature_ids,
)

# Three groupings of the same samples. The group sizes are what differ between
# them, since the pseudo-F weights each group's sum of squares by its size:
# equal sizes, unequal sizes, and one group with a single sample.
sample_data = pd.DataFrame(
    {
        "equal_groups": ["a"] * 4 + ["b"] * 4 + ["c"] * 4,
        "unequal_groups": ["a"] * 3 + ["b"] * 4 + ["c"] * 5,
        "singleton_group": ["a"] * 1 + ["b"] * 5 + ["c"] * 6,
    },
    index=sample_ids,
)

clr_values = clr(counts.to_numpy(dtype=float))
distances = DistanceMatrix(
    squareform(pdist(clr_values, metric="euclidean")),
    ids=sample_ids,
)

permanova_rows = []
for grouping_variable in ["equal_groups", "unequal_groups", "singleton_group"]:
    result = permanova(
        distances,
        sample_data,
        column=grouping_variable,
        permutations=0,
    )
    permanova_rows.append(
        {
            "grouping_variable": grouping_variable,
            "f_value": result["test statistic"],
        }
    )

# permdisp() needs at least three samples per group, so only the unequal
# grouping applies. The CLR data span 5 dimensions (features minus one): 2 axes
# truncates the ordination, and 10, scikit-bio's default, is more than the data
# span.
permdisp_rows = []
permdisp_distance_rows = []
grouping_variable = "unequal_groups"
for dimensions in [2, 10]:
    result = permdisp(
        distances,
        sample_data,
        column=grouping_variable,
        test="centroid",
        permutations=0,
        method="eigh",
        dimensions=dimensions,
    )
    f_value = result["test statistic"]
    permdisp_rows.append(
        {
            "grouping_variable": grouping_variable,
            "dimensions": dimensions,
            "f_value": f_value,
        }
    )

    # permdisp() reports only the statistic. The distances to the group
    # centroids are recomputed here from the same ordination, as scikit-bio's
    # _compute_groups() does, and checked to give scikit-bio's statistic.
    ordination = pcoa(distances, method="eigh", dimensions=dimensions)
    points = ordination.samples.loc[sample_ids]
    groups = sample_data.loc[sample_ids, grouping_variable]
    centroids = points.groupby(groups).mean()
    own_centroids = centroids.loc[groups].to_numpy()
    distance = np.sqrt(((points.to_numpy() - own_centroids) ** 2).sum(axis=1))

    f_value_from_distances = f_oneway(
        *[distance[(groups == level).to_numpy()] for level in centroids.index]
    ).statistic
    if not np.isclose(f_value_from_distances, f_value, rtol=1e-12, atol=0):
        raise RuntimeError(
            "the recomputed distances do not give scikit-bio's permdisp statistic"
        )

    for sample_id, group, value in zip(sample_ids, groups, distance):
        permdisp_distance_rows.append(
            {
                "grouping_variable": grouping_variable,
                "dimensions": dimensions,
                "sample_id": sample_id,
                "group": group,
                "distance": value,
            }
        )

output_directory.mkdir(parents=True, exist_ok=True)

# %.17g round-trips every double exactly.
write_options = {"sep": "\t", "float_format": "%.17g"}

counts.to_csv(
    output_directory / "counts.tsv", index_label="sample_id", **write_options
)
sample_data.to_csv(
    output_directory / "sample_data.tsv", index_label="sample_id", **write_options
)
pd.DataFrame(permanova_rows).to_csv(
    output_directory / "permanova.tsv", index=False, **write_options
)
pd.DataFrame(permdisp_rows).to_csv(
    output_directory / "permdisp.tsv", index=False, **write_options
)
pd.DataFrame(permdisp_distance_rows).to_csv(
    output_directory / "permdisp_distances.tsv", index=False, **write_options
)
