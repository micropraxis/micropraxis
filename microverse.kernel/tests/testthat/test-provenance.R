test_that("provenance accumultes", {
  x <- mvd(counts = test_counts(), metadata = test_metadata())

  x <- replace_zeros(x, method = "pseudocount", value = 0.5)
  expect_length(x$provenance, 1)
  expect_provenance_step(
    x,
    step = "replace_zeros",
    args = list(method = "pseudocount", value = 0.5)
  )

  x <- clr(x)
  expect_length(x$provenance, 2)
  expect_provenance_step(x, step = "clr")
})
