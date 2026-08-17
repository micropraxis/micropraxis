describe("permanova", {
  it("runs without error on dirichlet community estimates", {
    x <- micropraxis(
      counts = moving_pictures$counts,
      sample_data = moving_pictures$sample_data[
        rownames(moving_pictures$counts),
      ]
    ) |>
      dirichlet_community_estimates(replicates = 12, pseudocount = 0.5) |>
      clr(base = exp(1))

    testthat::expect_no_error(permanova(
      x,
      grouping_variable = "BodySite",
      permutation_count = 3
    ))
  })

  it("fails to run on divnet community estimates", {
    x <- micropraxis(
      counts = moving_pictures$counts[, 1:10],
      sample_data = moving_pictures$sample_data[
        rownames(moving_pictures$counts),
      ]
    )

    x <- suppressMessages(divnet_community_estimates(
      x,
      formula = ~BodySite,
      base_taxa_index = 1,
      em_iterations = 10,
      em_burn = 5,
      mc_iterations = 10,
      mc_burn = 5,
      step_size = 0.01,
      zero_replacement_value = 0.5,
      bootstrap_replicates = 2
    ))

    x <- x |> clr(base = exp(1))

    testthat::expect_error(permanova(
      x,
      grouping_variable = "BodySite",
      permutation_count = 3
    ))
  })

  it("has the correct class hierarchy when run on dirichlet community estimates", {
    result <- micropraxis(
      counts = moving_pictures$counts,
      sample_data = moving_pictures$sample_data[
        rownames(moving_pictures$counts),
      ]
    ) |>
      dirichlet_community_estimates(replicates = 12, pseudocount = 0.5) |>
      clr(base = exp(1)) |>
      permanova(
        grouping_variable = "BodySite",
        permutation_count = 3
      )

    expect_s3_class(result, "micropraxis_quantified_permanova")
    expect_s3_class(result, "micropraxis_permanova")
    expect_s3_class(result, "micropraxis")
  })

  it("has the correct class hierarchy when run on micropraxis objects", {
    result <- micropraxis(
      counts = moving_pictures$counts,
      sample_data = moving_pictures$sample_data[
        rownames(moving_pictures$counts),
      ]
    ) |>
      replace_zeros_pseudocount(0.5) |>
      clr(base = exp(1)) |>
      permanova(
        grouping_variable = "BodySite",
        permutation_count = 3
      )

    expect_s3_class(result, "micropraxis_permanova")
    expect_s3_class(result, "micropraxis")
  })

  it("extends the provenance chain", {
    result <- micropraxis(
      counts = moving_pictures$counts,
      sample_data = moving_pictures$sample_data[
        rownames(moving_pictures$counts),
      ]
    ) |>
      dirichlet_community_estimates(replicates = 12, pseudocount = 0.5) |>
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
