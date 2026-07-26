describe("permanova", {
  describe("smoke test", {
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
        permutation_count = 10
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
        permutation_count = 10
      ))
    })
  })
})
