# Correctness ----------------------------------------------------------------

test_that("shannon is correct", {
  counts_to_proportions <- function(samples_x_taxa) {
    apply(samples_x_taxa, 1, function(sample) {
      sample / sum(sample)
    }) |>
      t()
  }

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

  make_community_estimates <- function() {
    # Use internal function to directly construct data how we want it for the test
    new_community_estimates(
      community_estimate = counts_to_proportions(counts),
      replicates = lapply(1:4, function(x) {
        counts_to_proportions(counts + x)
      }),
      method = "divnet",
      data_type = "proportions",
      sample_ids = rownames(counts),
      feature_ids = colnames(counts),
      provenance = list()
    )
  }

  test_that("shannon computes entropy correctly (base 2) for divnet style estimates", {
    ce <- make_community_estimates()
    ce$method <- "divnet"

    result <- shannon2(ce, base = 2)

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

  test_that("shannon computes entropy correctly (base 2) for dirichlet style estimates", {
    ce <- make_community_estimates()
    ce$method <- "dirichlet"

    result <- shannon2(ce, base = 2)

    # Basically this, but calculated by hand
    # sapply(1:4, function(x) do_shannon(counts + x, base = 2)) |>
    #   apply(1, mean, na.rm = TRUE)
    expect_equal(
      object = result$values[["sample_1"]],
      expected = 1.520151,
      tolerance = 0.00001
    )
    expect_equal(
      object = result$values[["sample_2"]],
      expected = 1.558186,
      tolerance = 0.00001
    )

    # Basically this, but calculated by hand
    # sapply(1:4, function(x) do_shannon(counts + x, base = 2)) |>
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
