# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

example_data <- function() {
  count_data <- matrix(
    # fmt: skip
    c(
      # Sample 1
      0, 0, 0, 1, 10,
      # Sample 2
      0, 0, 1, 2, 20,
      # Sample 3
      0, 1, 2, 3, 30,
      # Sample 4
      1, 2, 3, 4, 40
    ),
    byrow = TRUE,
    nrow = 4,
    ncol = 5,
    dimnames = list(
      Samples = paste0("Sample_", 1:4),
      Features = paste0("Feature_", 1:5)
    )
  )

  sample_data <- data.frame(
    Location = c("Spain", "Spain", "Portugal", "Spain"),
    Season = c("Summer", "Summer", "Winter", "Winter"),
    Silliness = c("Silly", "Silly", "Silly", "Silly"),
    row.names = paste0("Sample_", 1:4),
    stringsAsFactors = FALSE
  )

  micropraxis(counts = count_data, sample_data = sample_data)
}

test_that("shannon values are reasonable", {})

test_that("variance is reasonable", {})

test_that("divnet_community_estimates requires mpd data", {})

test_that("state errors", {
  test_that("it requires counts or proportions/RAs", {})
  test_that("it can accept zero replaced values", {})
})

test_that("it returns object with correct class hierarchy", {})

test_that("it sets method to 'dirichlet'", {})

test_that("provenance", {
  test_that("it extends the source mpd provenance chain", {
    x <- example_data() |>
      select_samples(2:4) |>
      dirichlet_community_estimates(replicates = 3, pseudocount = 0.5)

    expect_length(provenance(x), 3)
    expect_provenance_step(
      x,
      step = "dirichlet_community_estimates",
      args = list(
        replicates = 3,
        pseudocount = 0.5
      )
    )
  })
})

test_that("it fails gracefully with bogus inputs", {})

test_that("it stores the data type", {})
test_that("it stores the sample IDs", {})
test_that("it stores the feature IDs", {})

test_that("it stores the sample data", {
  x <- example_data()

  result <- x |>
    dirichlet_community_estimates(replicates = 3, pseudocount = 0.5)

  expect_equal(sample_data(result), sample_data(x))
})

describe("weird-ish inputs", {
  it("works when there is only one sample", {
    x <- example_data() |> select_samples("Sample_4")

    expect_no_error(dirichlet_community_estimates(
      x,
      replicates = 3,
      pseudocount = 0.5
    ))
  })

  it("throws dispatch error if input data class isn't micropraxis mpd", {
    x <- example_data() |>
      dirichlet_community_estimates(
        replicates = 3,
        pseudocount = 0.5
      )

    expect_error(
      dirichlet_community_estimates(
        x,
        replicates = 3,
        pseudocount = 0.5
      ),
      class = "micropraxis_dispatch_error"
    )
  })
})
