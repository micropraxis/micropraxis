describe("permanova", {
  describe("smoke test", {
    it("runs without error", {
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
  })
})
