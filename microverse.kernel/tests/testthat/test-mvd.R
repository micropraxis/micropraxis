test_that("mvd has correct class hierarchy", {
  x <- mvd(counts = matrix(), metadata = data.frame())
  expect_s3_class(x, "mvd")
  expect_s3_class(x, "microverse")
})

test_that("mvd stores fields correctly", {
  # TODO: probably need to normalize this into either matrix or df?
  counts <- matrix(1:6, nrow = 2)
  metadata <- data.frame(sample = c("a", "b"))

  x <- mvd(counts = counts, metadata = metadata)

  expect_identical(x$counts, counts)
  expect_identical(x$metadata, metadata)
})

test_that("mvd state and provenance default to empty lists", {
  x <- mvd(counts = matrix(), metadata = data.frame())

  expect_identical(x$state, list())
  expect_identical(x$provenance, list())
})

test_that("mvd accepts explicit state and provenance", {
  # These are just placeholders for real data
  state <- list(normalized = TRUE)
  provenance <- list(created_by = "test")

  x <- mvd(
    counts = matrix(),
    metadata = data.frame(),
    state = state,
    provenance = provenance
  )

  expect_identical(x$state, state)
  expect_identical(x$provenance, provenance)
})
