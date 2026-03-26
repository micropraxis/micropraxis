test_that("clr records provenance step", {
  x <- mvd(counts = test_counts(), metadata = test_metadata()) |>
    clr()

  expect_provenance_step(x, step = "clr")
})
