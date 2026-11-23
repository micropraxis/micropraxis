# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("permanova", {
  example_mpd_object <- micropraxis(
    counts = moving_pictures$counts[, 1:20],
    sample_data = moving_pictures$sample_data[
      rownames(moving_pictures$counts),
    ]
  )

  DIRICHLET_REPLICATES <- 3

  it("runs without error on dirichlet community estimates", {
    x <- example_mpd_object |>
      dirichlet_community_estimates(
        replicates = DIRICHLET_REPLICATES,
        pseudocount = 0.5
      ) |>
      clr(base = exp(1))

    testthat::expect_no_error(permanova(
      x,
      grouping_variable = "BodySite",
      permutation_count = 3
    ))
  })

  it("has the correct class hierarchy when run on dirichlet community estimates", {
    result <- example_mpd_object |>
      dirichlet_community_estimates(
        replicates = DIRICHLET_REPLICATES,
        pseudocount = 0.5
      ) |>
      clr(base = exp(1)) |>
      permanova(
        grouping_variable = "BodySite",
        permutation_count = 3
      )

    expect_s3_class(result, "micropraxis_quantified_permanova")
    expect_s3_class(result, "micropraxis_permanova")
    expect_s3_class(result, "micropraxis")
  })

  it("extends the provenance chain", {
    result <- example_mpd_object |>
      dirichlet_community_estimates(
        replicates = DIRICHLET_REPLICATES,
        pseudocount = 0.5
      ) |>
      clr(base = exp(1)) |>
      permanova(
        grouping_variable = "BodySite",
        permutation_count = 3
      )

    expect_length(provenance(result), 4)
    expect_provenance_step(
      result,
      step = "permanova",
      args = list(grouping_variable = "BodySite", permutation_count = 3)
    )
  })
})
