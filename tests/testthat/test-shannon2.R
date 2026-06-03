# Correctness ----------------------------------------------------------------

test_that("shannon is correct", {
  counts_to_proportions <- function(samples_x_taxa) {
    apply(samples_x_taxa, 1, function(sample) {
      sample / sum(sample)
    }) |>
      t()
  }

  test_that("shannon computes entropy correctly (base 2)", {
    # sample_1: counts [2, 2, 0] -> proportions [0.5, 0.5] -> H = 1 bit
    # sample_2: counts [4, 2, 2] -> proportions [0.5, 0.25, 0.25] -> H = 1.5 bits
    counts <- matrix(
      c(
        # sample_1
        2,
        2,
        0.0,
        # sample_2
        4,
        2,
        2
      ),
      byrow = TRUE,
      nrow = 2,
      dimnames = list(
        c("sample_1", "sample_2"),
        c("asv_1", "asv_2", "asv_3")
      )
    )

    # Use internal function to directly construct data how we want it for the test
    result <- new_community_estimates(
      community_estimate = counts_to_proportions(counts),
      replicates = lapply(1:4, function(x) {
        counts_to_proportions(counts + x)
      }),
      method = "divnet",
      data_type = "proportions",
      sample_ids = rownames(counts),
      feature_ids = colnames(counts),
      provenance = list()
    ) |>
      shannon2(base = 2)

    expect_equal(object = result$values[["sample_1"]], expected = 1)
    expect_equal(object = result$values[["sample_2"]], expected = 1.5)

    # Basically this, but calculated by hand
    # sapply(1:4, function(x) shannon(counts + x, base = 2)) |>
    #   apply(1, var, na.rm = TRUE)
    expect_equal(
      object = result$variances[["sample_1"]],
      expected = 0.002530525,
      tolerance = 0.00001
    )
    expect_equal(
      object = result$variances[["sample_2"]],
      expected = 0.000190256,
      tolerance = 0.00001
    )
  })
})
