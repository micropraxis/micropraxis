# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

test_that("mvd has correct class hierarchy", {
  x <- mvd(counts = test_counts(), metadata = test_metadata())
  expect_s3_class(x, "mvd")
  expect_s3_class(x, "microverse")
})

test_that("mvd stores fields correctly", {
  counts <- test_counts()
  metadata <- test_metadata()

  x <- mvd(counts = counts, metadata = metadata)

  expect_identical(x$counts, counts)
  expect_identical(x$metadata, metadata)
})

test_that("mvd provenance defaults to empty list", {
  x <- mvd(counts = test_counts(), metadata = test_metadata())
  expect_identical(x$provenance, list())
})

# State initialisation -------------------------------------------------------

test_that("mvd initialises state$data_type to 'counts'", {
  x <- mvd(counts = test_counts())
  expect_identical(x$state$data_type, "counts")
})

test_that("mvd initialises state$zeros_absent to FALSE when counts contain zeros", {
  counts <- matrix(
    c(1.0, 0.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- mvd(counts = counts)
  expect_identical(x$state$zeros_absent, FALSE)
})

test_that("mvd initialises state$zeros_absent to TRUE when counts contain no zeros", {
  counts <- matrix(
    c(1.0, 2.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  x <- mvd(counts = counts)
  expect_identical(x$state$zeros_absent, TRUE)
})

# Coercing the counts --------------------------------------------------------

test_that("data frame counts are coerced to matrix", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  df <- as.data.frame(m)
  obj <- mvd(df)
  expect_true(is.matrix(obj$counts))
  expect_equal(object = obj$counts, expected = m)
})

test_that("integer counts matrix is coerced to double storage mode", {
  m <- matrix(1L:4L, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  expect_identical(storage.mode(m), "integer")
  obj <- mvd(m)
  expect_identical(storage.mode(obj$counts), "double")
})

test_that("double counts matrix keeps double storage mode", {
  m <- matrix(1.0:4.0, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  obj <- mvd(m)
  expect_identical(storage.mode(obj$counts), "double")
})

# Names are required on the counts -------------------------------------------

test_that("missing row names on counts raises an error", {
  m <- matrix(1:4, nrow = 2, dimnames = list(NULL, c("f1", "f2")))
  expect_error(mvd(m), "counts must have row names")
})

test_that("missing column names on counts raises an error", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), NULL))
  expect_error(mvd(m), "counts must have column names")
})

# Invalid input throws assertion_error ---------------------------------------

# TODO: might want a few more tests for this behavior?

# TODO: probably need to ensure the user doesn't accidentally provide something
# else though....

test_that("invalid counts input throws assertion_error", {
  m <- matrix(1:4, nrow = 2, dimnames = list(NULL, c("f1", "f2")))
  expect_error(mvd(m), class = "assertion_error")
})

# Valid and Invalid counts data ----------------------------------------------

test_that("integer counts are fine", {
  m <- matrix(
    1:4,
    nrow = 2,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2")
    )
  )
  expect_no_error(mvd(m))
})

test_that("counts represented as doubles are fine", {
  m <- matrix(
    c(1.0, 2.0, 3.0, 4.0),
    nrow = 2,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2")
    )
  )
  expect_no_error(mvd(m))
})


# TODO: this actually should probably be an error since these aren't counts, but
# the user thinks they are.
test_that("double 'counts' are fine", {
  m <- matrix(
    c(1.1, 2.2, 3.3, 4.4),
    nrow = 2,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2")
    )
  )
  expect_no_error(mvd(m))
})

test_that("non-numeric counts raise an error", {
  m <- matrix(
    c("1", "2", "3", "4"),
    nrow = 2,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2")
    )
  )
  expect_error(mvd(m), class = "assertion_error")
})


# Counts content rules -------------------------------------------------------

test_that("empty counts matrix raises an error", {
  m <- matrix(numeric(0), nrow = 0, ncol = 0)
  expect_error(mvd(m), "counts must have row names")
})

test_that("counts with duplicate row names raises an error", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s1"), c("f1", "f2")))
  # TODO: this will be an actual R error
  expect_error(mvd(m))
})

test_that("counts with duplicate column names raises an error", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f1")))
  expect_error(mvd(m), "feature_ids must be unique")
})

test_that("counts with Inf values raises an error", {
  m <- matrix(
    c(1, Inf, 3, 4),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )

  # TODO: switch all error assertions to asserting a class
  expect_error(
    mvd(m),
    regexp = "counts must contain only finite values",
    class = "assertion_error"
  )
})

test_that("counts with NA values raise error", {
  m <- matrix(
    c(1, NA, 3, 4),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  expect_error(mvd(m), class = "assertion_error")
})

# Canonical IDs are set up correctly -----------------------------------------

test_that("sample_ids equals rownames of counts", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  obj <- mvd(m)
  expect_identical(obj$sample_ids, c("s1", "s2"))
})

test_that("feature_ids equals colnames of counts", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  obj <- mvd(m)
  expect_identical(obj$feature_ids, c("f1", "f2"))
})

# Metadata is resolved correctly ---------------------------------------------

test_that("NULL metadata produces a data frame with sample_id column", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  obj <- mvd(m)
  expect_true(is.data.frame(obj$metadata))
  expect_true("sample_id" %in% names(obj$metadata))
  expect_identical(obj$metadata$sample_id, c("s1", "s2"))
})

test_that("NULL metadata row names equal sample_ids", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  obj <- mvd(m)
  expect_identical(rownames(obj$metadata), c("s1", "s2"))
})

test_that("matrix metadata is coerced to data frame", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  md <- matrix(c("a", "b"), nrow = 2, dimnames = list(c("s1", "s2"), "group"))
  obj <- mvd(m, metadata = md)
  expect_true(is.data.frame(obj$metadata))
})

test_that("metadata without row names raises an error", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  md <- data.frame(group = c("a", "b"))
  expect_error(
    mvd(m, metadata = md),
    "sample IDs specified in rownames of metadata and counts must match"
  )
})

test_that("metadata with extra row name raises an error", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  md <- data.frame(group = c("a", "b", "c"), row.names = c("s1", "s2", "s3"))
  expect_error(
    mvd(m, metadata = md),
    "sample IDs specified in rownames of metadata and counts must match"
  )
})

test_that("metadata with missing row name raises an error", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  md <- data.frame(group = "a", row.names = "s1")
  expect_error(
    mvd(m, metadata = md),
    "sample IDs specified in rownames of metadata and counts must match"
  )
})

test_that("metadata with zero columns raises an error", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  md <- data.frame(row.names = c("s1", "s2"))
  expect_error(mvd(m, metadata = md), "metadata must have at least one column")
})

test_that("out-of-order metadata is reordered with a warning", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  md <- data.frame(group = c("b", "a"), row.names = c("s2", "s1"))
  expect_warning(
    obj <- mvd(m, metadata = md),
    "metadata rows have been reordered to match counts"
  )
  expect_identical(rownames(obj$metadata), c("s1", "s2"))
  expect_identical(obj$metadata$group, c("a", "b"))
})

test_that("correctly ordered metadata does not trigger a warning", {
  m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
  md <- data.frame(group = c("a", "b"), row.names = c("s1", "s2"))
  expect_no_warning(mvd(m, metadata = md))
})

# Rownames are synchronised properly -----------------------------------------

test_that("rownames(counts) identical to sample_ids after construction", {
  obj <- mvd(counts = test_counts(), metadata = test_metadata())
  expect_identical(rownames(obj$counts), obj$sample_ids)
})

test_that("rownames(metadata) identical to sample_ids after construction", {
  obj <- mvd(counts = test_counts(), metadata = test_metadata())
  expect_identical(rownames(obj$metadata), obj$sample_ids)
})

test_that("colnames(counts) identical to feature_ids after construction", {
  obj <- mvd(counts = test_counts(), metadata = test_metadata())
  expect_identical(colnames(obj$counts), obj$feature_ids)
})

# audit_mvd ------------------------------------------------------------------

test_that("audit_mvd throws internal_error for a malformed object", {
  # Directly corrupt an mvd object to simulate a package bug.
  x <- mvd(counts = test_counts())
  x$counts <- "not a matrix"

  expect_error(audit_mvd(x), class = "internal_error")
})

# add_step -------------------------------------------------------------------

test_that("add_step appends a step record to provenance", {
  obj <- mvd(counts = test_counts(), metadata = test_metadata())
  obj2 <- add_step(obj, step = "my_step", args = list(a = 1))
  expect_length(obj2$provenance, 1L)
  expect_identical(obj2$provenance[[1]]$step, "my_step")
  expect_identical(obj2$provenance[[1]]$args, list(a = 1))
})

test_that("add_step with no args defaults to an empty list", {
  obj <- mvd(counts = test_counts(), metadata = test_metadata())
  obj2 <- add_step(obj, step = "my_step")
  expect_identical(obj2$provenance[[1]]$args, list())
})

test_that("add_step does not mutate the original object", {
  obj <- mvd(counts = test_counts(), metadata = test_metadata())
  add_step(obj, step = "my_step")
  expect_length(obj$provenance, 0L)
})
