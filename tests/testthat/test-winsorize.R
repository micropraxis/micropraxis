test_that("winsorize checks data and state", {
  test_that("winsorize throws if data isn't counts", {
    # Some log transformed data
    x <- test_mpd_clr()

    expect_error(
      winsorize(x, outlier_percentage = 0.03),
      class = "micropraxis_state_error"
    )
  })

  test_that("winsorize throws if data is already winsorized", {
    x <- micropraxis(counts = test_counts()) |>
      winsorize(outlier_percentage = 0.03)

    expect_error(
      winsorize(x, outlier_percentage = 0.03),
      class = "micropraxis_state_error"
    )
  })

  test_that("winsorize throws if data has been zero replaced", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_pseudocount(value = 0.5)

    expect_error(
      winsorize(x, outlier_percentage = 0.03),
      class = "micropraxis_state_error"
    )
  })
})

# Provenance -----------------------------------------------------------------

test_that("winsorize handles provenance", {
  x <- micropraxis(counts = test_counts())
  expect_length(x$provenance, 0)

  x <- x |> winsorize(outlier_percentage = 0.03)

  expect_length(x$provenance, 1)
  expect_provenance_step(
    x,
    step = "winsorize",
    args = list(outlier_percentage = 0.03)
  )
})
