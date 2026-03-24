test_that("replace_zeros records provenance step with args", {
  x <- mvd(counts = test_counts(), metadata = test_metadata())
  x <- replace_zeros(x, method = "pseudocount", value = 0.5)

  expect_provenance_step(
    x,
    step = "replace_zeros",
    args = list(method = "pseudocount", value = 0.5)
  )
})
