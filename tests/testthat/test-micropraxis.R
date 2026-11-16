# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

test_that("mpd has correct class hierarchy", {
  x <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
  expect_s3_class(x, "micropraxis_mpd")
  expect_s3_class(x, "micropraxis")
})

test_that("mpd stores fields correctly", {
  counts <- test_counts()
  sample_data <- test_sample_data()

  x <- micropraxis(counts = counts, sample_data = sample_data)

  expect_identical(x$counts, counts)
  expect_identical(x$sample_data, sample_data)
})

test_that("it starts the provenance chain", {
  x <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
  expect_identical(
    provenance(x),
    new_provenance() |>
      append_step(
        step = "micropraxis",
        args = list(
          counts = test_counts(),
          sample_data = test_sample_data(),
          taxonomy = NULL
        ),
        call = quote(micropraxis(
          counts = test_counts(),
          sample_data = test_sample_data()
        ))
      )
  )
})

# State initialisation -------------------------------------------------------

test_that("mpd initialises data_type to 'counts'", {
  x <- micropraxis(counts = test_counts())
  expect_identical(data_type(x), "counts")
})

test_that("counts are coerced properly", {
  test_that("data frame counts are coerced to matrix", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    df <- as.data.frame(m)
    obj <- micropraxis(df)
    expect_true(is.matrix(obj$counts))
    expect_equal(object = obj$counts, expected = m)
  })

  test_that("integer counts matrix is coerced to double storage mode", {
    m <- matrix(1L:4L, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    expect_identical(storage.mode(m), "integer")
    obj <- micropraxis(m)
    expect_identical(storage.mode(obj$counts), "double")
  })

  test_that("double counts matrix keeps double storage mode", {
    m <- matrix(
      1.0:4.0,
      nrow = 2,
      dimnames = list(c("s1", "s2"), c("f1", "f2"))
    )
    obj <- micropraxis(m)
    expect_identical(storage.mode(obj$counts), "double")
  })

  test_that("integer counts are fine", {
    m <- matrix(
      1:4,
      nrow = 2,
      dimnames = list(
        c("sample_1", "sample_2"),
        c("asv_1", "asv_2")
      )
    )
    expect_no_error(micropraxis(m))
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
    expect_no_error(micropraxis(m))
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
    expect_no_error(micropraxis(m))
  })
})

# Names are required on the counts -------------------------------------------

test_that("names are required on the counts", {
  test_that("missing row names on counts raises an error", {
    m <- matrix(1:4, nrow = 2, dimnames = list(NULL, c("f1", "f2")))
    expect_error(micropraxis(m), "counts must have row names")
  })

  test_that("missing column names on counts raises an error", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), NULL))
    expect_error(micropraxis(m), "counts must have column names")
  })
})

test_that("invalid inputs throw assertion errors", {
  # TODO: might want a few more tests for this behavior?

  # TODO: probably need to ensure the user doesn't accidentally provide something
  # else though....

  test_that("invalid counts throw errors", {
    test_that("invalid counts input throws assertion_error", {
      m <- matrix(1:4, nrow = 2, dimnames = list(NULL, c("f1", "f2")))
      expect_error(micropraxis(m), class = "micropraxis_assertion_error")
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
      expect_error(micropraxis(m), class = "micropraxis_assertion_error")
    })

    test_that("empty counts matrix raises an error", {
      m <- matrix(numeric(0), nrow = 0, ncol = 0)
      expect_error(micropraxis(m), class = "micropraxis_assertion_error")
    })

    test_that("counts with duplicate row names raises an error", {
      m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s1"), c("f1", "f2")))
      expect_error(micropraxis(m), class = "micropraxis_assertion_error")
    })

    test_that("counts with duplicate column names raises an error", {
      m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f1")))
      expect_error(micropraxis(m), class = "micropraxis_assertion_error")
    })

    test_that("counts with Inf values raises an error", {
      m <- matrix(
        c(1, Inf, 3, 4),
        nrow = 2,
        dimnames = list(c("s1", "s2"), c("f1", "f2"))
      )

      # TODO: switch all error assertions to asserting a class
      expect_error(
        micropraxis(m),
        regexp = "counts must contain only finite values",
        class = "micropraxis_assertion_error"
      )
    })

    test_that("counts with NA values raise error", {
      m <- matrix(
        c(1, NA, 3, 4),
        nrow = 2,
        dimnames = list(c("s1", "s2"), c("f1", "f2"))
      )
      expect_error(micropraxis(m), class = "micropraxis_assertion_error")
    })

    test_that("negative counts raise errors", {})
    test_that("proportions raise errors unless user specifies them", {})

    # TODO: test proportions and clr too, though, it's trickier as you can't
    # directly construct those.
    describe("when data_type is counts", {
      test_that("every sample must contain at least one non-zero value", {
        m <- matrix(
          c(1, 2, 3, 0, 0, 0),
          nrow = 2,
          ncol = 3,
          byrow = TRUE,
          dimnames = list(c("s1", "s2"), c("f1", "f2", "f3"))
        )

        expect_error(micropraxis(m), class = "micropraxis_assertion_error")
      })

      test_that("every feature must contain at least one non-zero value", {
        m <- matrix(
          c(1, 0, 0, 1, 0, 0),
          nrow = 2,
          ncol = 3,
          byrow = FALSE,
          dimnames = list(c("s1", "s2"), c("f1", "f2", "f3"))
        )

        expect_error(micropraxis(m), class = "micropraxis_assertion_error")
      })
    })
  })

  test_that("invalid taxonomy data throws", {
    # TODO: need to decide about valid and invalid data here. Probably use a character matrix?

    test_that("taxonomy column names must be unique", {
      m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
      tax <- data.frame(A = c("1", "2"), B = c("3", "4"))
      # Force column names to be duplicated
      colnames(tax) <- c("A", "A")
      expect_error(
        micropraxis(m, taxonomy = tax),
        class = "micropraxis_assertion_error"
      )
    })

    test_that("taxonomy data must character data", {
      m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))

      test_that("it can't be numeric", {
        expect_error(
          micropraxis(m, taxonomy = data.frame(A = 1:2, B = 3:4)),
          class = "micropraxis_assertion_error"
        )
      })

      test_that("factors are converted to characters, because we convert all taxonomy data to matrix", {
        expect_no_error(
          micropraxis(
            m,
            taxonomy = data.frame(
              A = as.factor(c("1", "2")),
              B = as.factor(c("3", "4")),
              row.names = c("f1", "f2")
            )
          )
        )
      })
    })

    test_that("taxonomy data must have colnames", {
      expect_error(
        micropraxis(
          counts = matrix(
            1:4,
            nrow = 2,
            dimnames = list(c("s1", "s2"), c("f1", "f2"))
          ),
          taxonomy = matrix(
            letters[1:4],
            nrow = 2,
            dimnames = list(letters[1:2], NULL)
          )
        ),
        class = "micropraxis_assertion_error"
      )
    })

    test_that("taxonomy data must have rownames", {
      expect_error(
        micropraxis(
          counts = matrix(
            1:4,
            nrow = 2,
            dimnames = list(c("s1", "s2"), c("f1", "f2"))
          ),
          taxonomy = matrix(
            letters[1:4],
            nrow = 2,
            dimnames = list(NULL, letters[1:2])
          )
        ),
        class = "micropraxis_assertion_error"
      )
    })

    test_that("taxonomy data rownames must match the feature IDs", {
      expect_error(
        micropraxis(
          counts = matrix(
            1:4,
            nrow = 2,
            dimnames = list(c("s1", "s2"), c("f1", "f2"))
          ),
          taxonomy = matrix(
            letters[1:4],
            nrow = 2,
            dimnames = list(c("A", "B"), c("Level1", "Level2"))
          )
        ),
        class = "micropraxis_assertion_error"
      )
    })
  })
})


test_that("Canonical IDs are set up correctly", {
  test_that("sample_ids equals rownames of counts", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    obj <- micropraxis(m)
    expect_identical(sample_ids(obj), c("s1", "s2"))
  })

  test_that("feature_ids equals colnames of counts", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    obj <- micropraxis(m)
    expect_identical(feature_ids(obj), c("f1", "f2"))
  })
})


test_that("sample data is resolved correctly", {
  test_that("NULL sample_data produces a data frame with sample_id column", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    obj <- micropraxis(m)
    expect_true(is.data.frame(obj$sample_data))
    expect_true("sample_id" %in% names(obj$sample_data))
    expect_identical(obj$sample_data$sample_id, c("s1", "s2"))
  })

  test_that("NULL sample_data row names equal sample_ids", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    obj <- micropraxis(m)
    expect_identical(rownames(obj$sample_data), c("s1", "s2"))
  })

  test_that("matrix sample_data is coerced to data frame", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    md <- matrix(c("a", "b"), nrow = 2, dimnames = list(c("s1", "s2"), "group"))
    obj <- micropraxis(m, sample_data = md)
    expect_true(is.data.frame(obj$sample_data))
  })

  test_that("sample_data without row names raises an error", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    md <- data.frame(group = c("a", "b"))
    expect_error(
      micropraxis(m, sample_data = md),
      "sample IDs specified in rownames of sample_data and counts must match"
    )
  })

  test_that("sample_data with extra row name raises an error", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    md <- data.frame(group = c("a", "b", "c"), row.names = c("s1", "s2", "s3"))
    expect_error(
      micropraxis(m, sample_data = md),
      "sample IDs specified in rownames of sample_data and counts must match"
    )
  })

  test_that("sample_data with missing row name raises an error", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    md <- data.frame(group = "a", row.names = "s1")
    expect_error(
      micropraxis(m, sample_data = md),
      "sample IDs specified in rownames of sample_data and counts must match"
    )
  })

  test_that("sample_data with zero columns raises an error", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    md <- data.frame(row.names = c("s1", "s2"))
    expect_error(
      micropraxis(m, sample_data = md),
      "sample_data must have at least one column"
    )
  })

  test_that("out-of-order sample_data is reordered with a warning", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    md <- data.frame(group = c("b", "a"), row.names = c("s2", "s1"))
    expect_message(
      obj <- micropraxis(m, sample_data = md),
      "sample_data rows have been reordered to match counts",
      class = "micropraxis_message"
    )
    expect_identical(rownames(obj$sample_data), c("s1", "s2"))
    expect_identical(obj$sample_data$group, c("a", "b"))
  })

  test_that("correctly ordered sample_data does not trigger a warning", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    md <- data.frame(group = c("a", "b"), row.names = c("s1", "s2"))
    expect_no_warning(micropraxis(m, sample_data = md))
  })
})


test_that("Rownames are synchronised properly", {
  test_that("rownames(counts) identical to sample_ids after construction", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    expect_identical(rownames(obj$counts), sample_ids(obj))
  })

  test_that("rownames(sample_data) identical to sample_ids after construction", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    expect_identical(rownames(obj$sample_data), sample_ids(obj))
  })

  test_that("colnames(counts) identical to feature_ids after construction", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    expect_identical(colnames(obj$counts), feature_ids(obj))
  })
})

# audit_mpd ------------------------------------------------------------------

test_that("audit_mpd throws internal_error for a malformed object", {
  # Directly corrupt an mpd object to simulate a package bug.
  x <- micropraxis(counts = test_counts())
  x$counts <- "not a matrix"

  expect_error(audit_mpd(x), class = "micropraxis_internal_error")
})

# tbh I'm not sure what this entails. If user provides some sample metadata as a
# factor, then we should keep it a factor. If they provide it as character data,
# then we should keep it like that too. Some downstream functions like grouping
# and stuff does need to be aware if the groups are factors or not though.
test_that("micropraxis handles factors properly", {})

test_that("data field accessors", {
  test_that("counts() returns the counts matrix", {
    counts_mat <- test_counts()
    mpd <- micropraxis(counts = counts_mat, sample_data = test_sample_data())
    expect_identical(counts(mpd), counts_mat)
  })

  test_that("sample_data() returns the sample data frame", {
    sd <- test_sample_data()
    mpd <- micropraxis(counts = test_counts(), sample_data = sd)
    expect_identical(sample_data(mpd), sd)
  })

  test_that("taxonomy() returns the correct taxonomy data", {
    td <- test_taxonomy_data()
    mpd <- micropraxis(
      counts = test_counts(),
      sample_data = test_sample_data(),
      taxonomy = td
    )

    expect_identical(taxonomy(mpd), as.matrix(td))
  })

  test_that("sample_ids() returns the sample IDs", {
    sd <- test_sample_data()
    mpd <- micropraxis(counts = test_counts(), sample_data = sd)
    expect_identical(sample_ids(mpd), rownames(sd))
  })

  test_that("feature_ids() returns the feature IDs", {
    counts_mat <- test_counts()
    mpd <- micropraxis(counts = counts_mat, sample_data = test_sample_data())
    expect_identical(feature_ids(mpd), colnames(counts_mat))
  })

  test_that("sample_ids() is consistent with rownames of counts()", {
    mpd <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    expect_identical(sample_ids(mpd), rownames(counts(mpd)))
  })

  test_that("feature_ids() is consistent with colnames of counts()", {
    mpd <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    expect_identical(feature_ids(mpd), colnames(counts(mpd)))
  })

  test_that("normal R copy semantics...", {
    test_that("the matrix returned by counts doesn't break normal R copy semantics", {
      counts_mat <- test_counts()
      original_count_1_1 <- counts_mat[1, 1]
      new_count_1_1 <- original_count_1_1 * 10

      mpd <- micropraxis(counts = counts_mat, sample_data = test_sample_data())

      count_data <- mpd |> counts()
      count_data[1, 1] <- new_count_1_1

      # Both the counts stored in the mpd object and the one "returned" from the
      # mpd object are still the same.
      expect_identical(mpd$counts[1, 1], original_count_1_1)
      expect_identical(count_data[1, 1], new_count_1_1)
    })
  })
})

describe("check_mpd_fields", {
  it("throws if user tries to manually corrupt a micropraxis object", {
    mpd <- micropraxis(counts = test_counts(), sample_data = test_sample_data())

    rownames(mpd$counts) <- rep("AAA", times = nrow(mpd$counts))

    expect_error(
      check_mpd_fields(mpd, stop_fn = stop_assertion),
      class = "micropraxis_assertion_error"
    )
  })

  it("reports an internal error when auditing a count table with one feature", {
    mpd <- micropraxis(counts = test_counts())
    # Keep feature IDs consistent so only the two-feature invariant is violated.
    mpd$counts <- mpd$counts[, 1, drop = FALSE]
    mpd$feature_ids <- colnames(mpd$counts)

    expect_error(
      object = audit_mpd(mpd),
      regexp = "counts must contain at least two features",
      class = "micropraxis_internal_error"
    )
  })

  # TODO: would be nice to ensure the check_mpd hits every invariant that we care about...
})

test_that("taxonomy data can be provided as a matrix", {
  m <- matrix(
    1:4,
    nrow = 2,
    dimnames = list(c("sample1", "sample2"), c("feature1", "feature2"))
  )
  expect_no_error(
    micropraxis(
      m,
      taxonomy = matrix(
        letters[1:4],
        nrow = 2,
        ncol = 2,
        dimnames = list(c("feature1", "feature2"), c("taxlevel1", "taxlevel2"))
      )
    ),
    class = "micropraxis_assertion_error"
  )
})

describe("handling count tables with weird dimensions", {
  it("throws if the count table has only one feature", {
    counts <- matrix(
      1:10,
      nrow = 10,
      ncol = 1,
      dimnames = list(
        paste0("sample_", 1:10),
        "feature_1"
      )
    )

    expect_error(
      micropraxis(counts = counts),
      class = "micropraxis_assertion_error"
    )
  })

  it("TODO: does something if the count table has only one sample", {})
})

describe("printing", {
  it("prints a summary of the mpd", {
    x <- micropraxis(
      counts = matrix(
        c(10.0, 0.0, 5.0, 3.0, 8.0, 1.0),
        nrow = 2,
        ncol = 3,
        dimnames = list(
          c("sample_1", "sample_2"),
          c("asv_1", "asv_2", "asv_3")
        )
      ),
      sample_data = data.frame(
        sample = c("sample_1", "sample_2"),
        group = c("control", "treatment"),
        row.names = c("sample_1", "sample_2")
      ),
      taxonomy = data.frame(
        Phylum = c("phylum_1", "phylum_1", "phylum_2"),
        Genus = c("genus_1", "genus_2", "genus_3"),
        row.names = c("asv_1", "asv_2", "asv_3")
      )
    )

    expect_snapshot(print(x))
  })
})
