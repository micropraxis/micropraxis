# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

test_that("dataset has correct class hierarchy", {
  x <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
  expect_s3_class(x, "micropraxis_dataset")
  expect_s3_class(x, "micropraxis")
})

test_that("dataset stores fields correctly", {
  counts <- test_counts()
  sample_data <- test_sample_data()

  x <- micropraxis(counts = counts, sample_data = sample_data)

  expect_identical(x$counts, counts)
  expect_identical(x$sample_data, sample_data)
})

# Every list element is a public field, so changing these names is a versioned
# change and must be deliberate.
describe("dataset fields", {
  it("are exactly counts, sample_data, and taxonomy", {
    x <- micropraxis(counts = test_counts(), sample_data = test_sample_data())

    expect_named(
      object = unclass(x),
      expected = c("counts", "sample_data", "taxonomy")
    )
  })
})

test_that("it starts the provenance chain", {
  x <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
  expect_identical(
    provenance(x),
    new_provenance() |>
      append_step(
        step = "micropraxis",
        arguments = list(
          counts = test_counts(),
          sample_data = test_sample_data(),
          taxonomy = NULL,
          unassigned_taxonomy_labels = c("", "NA"),
          drop_empty_samples = FALSE,
          drop_empty_features = FALSE
        ),
        call = quote(micropraxis(
          counts = test_counts(),
          sample_data = test_sample_data()
        ))
      )
  )
})

# State initialisation -------------------------------------------------------

test_that("dataset initialises data_type to 'counts'", {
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

  # Non-whole counts are deliberately allowed: zero replacement produces them,
  # so a table whose zeros were already replaced must still be accepted.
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

test_that("invalid inputs throw argument errors", {
  test_that("invalid counts throw errors", {
    test_that("invalid counts input throws argument_error", {
      m <- matrix(1:4, nrow = 2, dimnames = list(NULL, c("f1", "f2")))
      expect_error(micropraxis(m), class = "micropraxis_argument_error")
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
      expect_error(micropraxis(m), class = "micropraxis_argument_error")
    })

    test_that("empty counts matrix raises an error", {
      m <- matrix(numeric(0), nrow = 0, ncol = 0)
      expect_error(micropraxis(m), class = "micropraxis_argument_error")
    })

    test_that("counts with duplicate row names raises an error", {
      m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s1"), c("f1", "f2")))
      expect_error(micropraxis(m), class = "micropraxis_argument_error")
    })

    test_that("counts with duplicate column names raises an error", {
      m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f1")))
      expect_error(micropraxis(m), class = "micropraxis_argument_error")
    })

    test_that("counts with Inf values raises an error", {
      m <- matrix(
        c(1, Inf, 3, 4),
        nrow = 2,
        dimnames = list(c("s1", "s2"), c("f1", "f2"))
      )

      expect_error(
        micropraxis(m),
        regexp = "counts must contain only finite values",
        class = "micropraxis_argument_error"
      )
    })

    test_that("counts with NA values raise error", {
      m <- matrix(
        c(1, NA, 3, 4),
        nrow = 2,
        dimnames = list(c("s1", "s2"), c("f1", "f2"))
      )
      expect_error(micropraxis(m), class = "micropraxis_argument_error")
    })

    test_that("negative counts raise errors", {
      m <- matrix(
        c(1, -2, 3, 4),
        nrow = 2,
        dimnames = list(c("s1", "s2"), c("f1", "f2"))
      )
      expect_error(
        micropraxis(m),
        regexp = "counts must not contain negative values; found 1",
        class = "micropraxis_argument_error"
      )
    })

    describe("when data_type is counts", {
      test_that("every sample must contain at least one non-zero value", {
        m <- matrix(
          c(1, 2, 3, 0, 0, 0),
          nrow = 2,
          ncol = 3,
          byrow = TRUE,
          dimnames = list(c("s1", "s2"), c("f1", "f2", "f3"))
        )

        expect_error(micropraxis(m), class = "micropraxis_argument_error")
      })

      test_that("every feature must contain at least one non-zero value", {
        m <- matrix(
          c(1, 0, 0, 1, 0, 0),
          nrow = 2,
          ncol = 3,
          byrow = FALSE,
          dimnames = list(c("s1", "s2"), c("f1", "f2", "f3"))
        )

        expect_error(micropraxis(m), class = "micropraxis_argument_error")
      })
    })
  })

  test_that("invalid taxonomy data throws", {
    test_that("taxonomy column names must be unique", {
      m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
      tax <- data.frame(
        A = c("1", "2"),
        B = c("3", "4"),
        row.names = c("f1", "f2")
      )
      # Force column names to be duplicated
      colnames(tax) <- c("A", "A")
      expect_error(
        micropraxis(m, taxonomy = tax),
        regexp = "taxonomy levels must be unique",
        class = "micropraxis_argument_error"
      )
    })

    test_that("taxonomy data must character data", {
      m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))

      test_that("it can't be numeric", {
        expect_error(
          micropraxis(
            m,
            taxonomy = data.frame(
              A = 1:2,
              B = 3:4,
              row.names = c("f1", "f2")
            )
          ),
          regexp = "taxonomy must contain only character data",
          class = "micropraxis_argument_error"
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
            dimnames = list(c("f1", "f2"), NULL)
          )
        ),
        regexp = "taxonomy levels must be named",
        class = "micropraxis_argument_error"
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
        regexp = "features in the taxonomy must be named",
        class = "micropraxis_argument_error"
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
        regexp = "feature IDs specified in rownames of taxonomy and counts",
        class = "micropraxis_argument_error"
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
  test_that("NULL sample_data produces a data frame with no columns", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    obj <- micropraxis(m)
    expect_identical(
      object = obj$sample_data,
      expected = data.frame(row.names = c("s1", "s2"))
    )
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

  test_that("sample_data with zero columns is accepted", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    md <- data.frame(row.names = c("s1", "s2"))
    obj <- micropraxis(m, sample_data = md)
    expect_identical(object = obj$sample_data, expected = md)
  })

  test_that("out-of-order sample_data is reordered with a message", {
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

  test_that("correctly ordered sample_data does not trigger a message", {
    m <- matrix(1:4, nrow = 2, dimnames = list(c("s1", "s2"), c("f1", "f2")))
    md <- data.frame(group = c("a", "b"), row.names = c("s1", "s2"))
    expect_no_message(micropraxis(m, sample_data = md))
  })
})


describe("taxonomy is aligned with the features in the counts", {
  describe("when the taxonomy rows are in a different order", {
    it("reorders the rows to match the feature IDs and emits a message", {
      taxonomy <- test_taxonomy_data()[
        c("asv_3", "asv_1", "asv_2"),
        ,
        drop = FALSE
      ]
      expect_message(
        object = obj <- micropraxis(test_counts(), taxonomy = taxonomy),
        regexp = "taxonomy rows have been reordered to match counts",
        class = "micropraxis_message"
      )
      expect_identical(
        object = rownames(obj$taxonomy),
        expected = c("asv_1", "asv_2", "asv_3")
      )
      # Each feature keeps its own taxonomy, not just its position.
      expect_equal(
        object = obj$taxonomy[, "Genus"],
        expected = c(asv_1 = "genus_1", asv_2 = "genus_2", asv_3 = "genus_3")
      )
    })
  })

  describe("when the taxonomy rows are already in feature order", {
    it("does not emit a message", {
      expect_no_message(
        object = micropraxis(test_counts(), taxonomy = test_taxonomy_data())
      )
    })
  })

  describe("when the taxonomy features do not match the counts features", {
    it("errors when the taxonomy has an extra feature", {
      taxonomy <- data.frame(
        Genus = paste0("genus_", 1:4),
        row.names = paste0("asv_", 1:4)
      )
      expect_error(
        object = micropraxis(test_counts(), taxonomy = taxonomy),
        regexp = "feature IDs specified in rownames of taxonomy and counts",
        class = "micropraxis_argument_error"
      )
    })

    it("errors when the taxonomy is missing a feature", {
      taxonomy <- test_taxonomy_data()[c("asv_1", "asv_2"), , drop = FALSE]
      expect_error(
        object = micropraxis(test_counts(), taxonomy = taxonomy),
        regexp = "feature IDs specified in rownames of taxonomy and counts",
        class = "micropraxis_argument_error"
      )
    })

    it("errors when the taxonomy has duplicated row names", {
      taxonomy <- matrix(
        c("phylum_1", "phylum_1", "phylum_2"),
        ncol = 1,
        dimnames = list(c("asv_1", "asv_1", "asv_3"), "Phylum")
      )
      expect_error(
        object = micropraxis(test_counts(), taxonomy = taxonomy),
        regexp = "taxonomy must have unique feature IDs",
        class = "micropraxis_argument_error"
      )
    })
  })
})

describe("unassigned taxonomy entries", {
  describe("with the default unassigned_taxonomy_labels", {
    it("replaces empty strings and the text \"NA\" with NA", {
      taxonomy <- matrix(
        c("phylum_1", "phylum_1", "phylum_2", "genus_1", "", "NA"),
        ncol = 2,
        dimnames = list(c("asv_1", "asv_2", "asv_3"), c("Phylum", "Genus"))
      )

      x <- micropraxis(test_counts(), taxonomy = taxonomy)

      expect_identical(
        object = x$taxonomy,
        expected = matrix(
          c("phylum_1", "phylum_1", "phylum_2", "genus_1", NA, NA),
          ncol = 2,
          dimnames = list(c("asv_1", "asv_2", "asv_3"), c("Phylum", "Genus"))
        )
      )
    })

    it("keeps NA entries as NA", {
      taxonomy <- data.frame(
        Phylum = c("phylum_1", "phylum_1", "phylum_2"),
        Genus = c("genus_1", NA, "genus_3"),
        row.names = c("asv_1", "asv_2", "asv_3")
      )

      x <- micropraxis(test_counts(), taxonomy = taxonomy)

      expect_identical(
        object = x$taxonomy[, "Genus"],
        expected = c(asv_1 = "genus_1", asv_2 = NA, asv_3 = "genus_3")
      )
    })
  })

  describe("with user-supplied unassigned_taxonomy_labels", {
    it("replaces only exact, case-sensitive matches with NA", {
      taxonomy <- data.frame(
        Genus = c("Unassigned", "unassigned", ""),
        row.names = c("asv_1", "asv_2", "asv_3")
      )

      x <- micropraxis(
        test_counts(),
        taxonomy = taxonomy,
        unassigned_taxonomy_labels = "Unassigned"
      )

      expect_identical(
        object = x$taxonomy[, "Genus"],
        expected = c(asv_1 = NA, asv_2 = "unassigned", asv_3 = "")
      )
    })

    it("keeps every entry as written when given character(0)", {
      taxonomy <- data.frame(
        Genus = c("genus_1", "NA", ""),
        row.names = c("asv_1", "asv_2", "asv_3")
      )

      x <- micropraxis(
        test_counts(),
        taxonomy = taxonomy,
        unassigned_taxonomy_labels = character(0)
      )

      expect_identical(
        object = x$taxonomy[, "Genus"],
        expected = c(asv_1 = "genus_1", asv_2 = "NA", asv_3 = "")
      )
    })
  })

  describe("when entries are only a rank prefix", {
    it("keeps them as names and warns, naming them", {
      taxonomy <- data.frame(
        Phylum = c("p__Bacillota", "p__Bacillota", "p__"),
        Genus = c("g__Lactobacillus", "g__", "g__"),
        row.names = c("asv_1", "asv_2", "asv_3")
      )

      expect_warning(
        object = x <- micropraxis(test_counts(), taxonomy = taxonomy),
        regexp = "only a rank prefix (\"p__\", \"g__\")",
        fixed = TRUE,
        class = "micropraxis_warning"
      )
      expect_identical(
        object = x$taxonomy,
        expected = as.matrix(taxonomy)
      )
    })

    it("replaces them with NA without a warning when they are listed", {
      taxonomy <- data.frame(
        Genus = c("g__Lactobacillus", "g__", "g__Bacteroides"),
        row.names = c("asv_1", "asv_2", "asv_3")
      )

      expect_no_warning(
        object = x <- micropraxis(
          test_counts(),
          taxonomy = taxonomy,
          unassigned_taxonomy_labels = "g__"
        )
      )
      expect_identical(
        object = x$taxonomy[, "Genus"],
        expected = c(
          asv_1 = "g__Lactobacillus",
          asv_2 = NA,
          asv_3 = "g__Bacteroides"
        )
      )
    })
  })

  it("records the supplied taxonomy and the labels in provenance", {
    taxonomy <- data.frame(
      Genus = c("genus_1", "", "genus_3"),
      row.names = c("asv_1", "asv_2", "asv_3")
    )

    x <- micropraxis(test_counts(), taxonomy = taxonomy)

    arguments <- provenance(x)[[1]]$arguments
    expect_identical(object = arguments$taxonomy, expected = taxonomy)
    expect_identical(
      object = arguments$unassigned_taxonomy_labels,
      expected = c("", "NA")
    )
  })

  describe("input validation", {
    it("rejects a non-character unassigned_taxonomy_labels", {
      expect_error(
        object = micropraxis(
          test_counts(),
          taxonomy = test_taxonomy_data(),
          unassigned_taxonomy_labels = NULL
        ),
        regexp = "unassigned_taxonomy_labels must be a character vector",
        class = "micropraxis_argument_error"
      )
    })

    it("rejects NA in unassigned_taxonomy_labels", {
      expect_error(
        object = micropraxis(
          test_counts(),
          taxonomy = test_taxonomy_data(),
          unassigned_taxonomy_labels = c("", NA)
        ),
        regexp = "unassigned_taxonomy_labels must be a character vector",
        class = "micropraxis_argument_error"
      )
    })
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

# audit_dataset ------------------------------------------------------------------

test_that("audit_dataset throws internal_error for a malformed object", {
  # Directly corrupt a dataset to simulate a package bug.
  x <- micropraxis(counts = test_counts())
  x$counts <- "not a matrix"

  expect_error(audit_dataset(x), class = "micropraxis_internal_error")
})

# Every constructor stamps through new_micropraxis_object(), so a dataset
# without a stamp means a constructor bypassed it.
test_that("audit_dataset throws internal_error for an unstamped object", {
  x <- micropraxis(counts = test_counts())
  attr(x, "micropraxis_major_version") <- NULL

  expect_error(audit_dataset(x), class = "micropraxis_internal_error")
})

# No public path leaves zeros after replacement today, so the counts are
# corrupted directly to simulate a replacement method with that bug.
describe("audit_dataset after zero replacement", {
  it("throws internal_error when zeros remain in the counts", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_constant(zero_replacement_value = 0.5)
    x$counts["sample_1", "asv_1"] <- 0

    expect_error(
      audit_dataset(x),
      regexp = "zeros remain in the counts after zero replacement",
      class = "micropraxis_internal_error"
    )
  })

  it("accepts a CLR value of exactly zero", {
    x <- test_dataset_clr()
    x$counts["sample_1", "asv_1"] <- 0

    expect_no_error(audit_dataset(x))
  })
})

# Objects from another major version --------------------------------------------

# Setting the stamp directly simulates reading a saved object that another major
# version of micropraxis built.
describe("a dataset from another major version", {
  other_major_dataset <- function() {
    x <- micropraxis(counts = test_counts())
    attr(x, "micropraxis_major_version") <- micropraxis_major_version() + 1L
    x
  }

  # Its fields may follow another major's layout, so a field error would hide
  # the real cause.
  it("fails validation with a version error, not a field error", {
    x <- other_major_dataset()
    x$counts <- "not a matrix"

    expect_error(
      validate_dataset(x, call = NULL),
      class = "micropraxis_version_error"
    )
  })

  it("is refused by accessors, naming the accessor in the error", {
    error <- expect_error(
      sample_ids(other_major_dataset()),
      class = "micropraxis_version_error"
    )

    expect_identical(object = error$call[[1]], expected = quote(sample_ids))
  })

  # Auto-printing reaches the method through an anonymous function, so print
  # names a fixed print(x) call rather than the one on the stack.
  it("is refused by print, naming print() in the error", {
    error <- expect_error(
      print(other_major_dataset()),
      class = "micropraxis_version_error"
    )

    expect_identical(object = error$call, expected = quote(print(x)))
  })
})

# tbh I'm not sure what this entails. If user provides some sample metadata as a
# factor, then we should keep it a factor. If they provide it as character data,
# then we should keep it like that too. Some downstream functions like grouping
# and stuff does need to be aware if the groups are factors or not though.
test_that("micropraxis handles factors properly", {
  counts <- matrix(
    c(1, 2, 3, 4),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2"))
  )
  sample_data <- data.frame(
    group = factor(
      c("treatment", "control"),
      levels = c("control", "treatment")
    ),
    row.names = c("s1", "s2")
  )

  x <- micropraxis(counts = counts, sample_data = sample_data)

  expect_identical(object = x$sample_data$group, expected = sample_data$group)
})

test_that("data fields and ID accessors", {
  test_that("the counts field holds the counts matrix", {
    counts_mat <- test_counts()
    mpd <- micropraxis(counts = counts_mat, sample_data = test_sample_data())
    expect_identical(mpd$counts, counts_mat)
  })

  test_that("the sample_data field holds the sample data frame", {
    sd <- test_sample_data()
    mpd <- micropraxis(counts = test_counts(), sample_data = sd)
    expect_identical(mpd$sample_data, sd)
  })

  test_that("the taxonomy field holds the taxonomy as a matrix", {
    td <- test_taxonomy_data()
    mpd <- micropraxis(
      counts = test_counts(),
      sample_data = test_sample_data(),
      taxonomy = td
    )

    expect_identical(mpd$taxonomy, as.matrix(td))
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

  test_that("sample_ids() is consistent with rownames of the counts field", {
    mpd <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    expect_identical(sample_ids(mpd), rownames(mpd$counts))
  })

  test_that("feature_ids() is consistent with colnames of the counts field", {
    mpd <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    expect_identical(feature_ids(mpd), colnames(mpd$counts))
  })
})

describe("check_dataset_fields", {
  it("throws if user tries to manually corrupt a micropraxis object", {
    mpd <- micropraxis(counts = test_counts(), sample_data = test_sample_data())

    rownames(mpd$counts) <- rep("AAA", times = nrow(mpd$counts))

    expect_error(
      check_dataset_fields(mpd, stop_fn = stop_argument),
      class = "micropraxis_argument_error"
    )
  })

  it("throws if rownames(sample_data) no longer match the sample IDs", {
    mpd <- micropraxis(counts = test_counts(), sample_data = test_sample_data())

    rownames(mpd$sample_data) <- c("other_1", "other_2")

    expect_error(
      check_dataset_fields(mpd, stop_fn = stop_argument),
      regexp = "rownames(sample_data) must be identical to sample_ids",
      fixed = TRUE,
      class = "micropraxis_argument_error"
    )
  })

  it("throws if colnames(counts) no longer match the feature IDs", {
    mpd <- micropraxis(counts = test_counts(), sample_data = test_sample_data())

    colnames(mpd$counts) <- c("other_1", "other_2", "other_3")

    expect_error(
      check_dataset_fields(mpd, stop_fn = stop_argument),
      regexp = "colnames(counts) must be identical to feature_ids",
      fixed = TRUE,
      class = "micropraxis_argument_error"
    )
  })

  it("throws if rownames(taxonomy) no longer match the feature IDs", {
    mpd <- micropraxis(
      counts = test_counts(),
      sample_data = test_sample_data(),
      taxonomy = test_taxonomy_data()
    )

    rownames(mpd$taxonomy) <- c("asv_3", "asv_2", "asv_1")

    expect_error(
      check_dataset_fields(mpd, stop_fn = stop_argument),
      regexp = "rownames(x$taxonomy) must be identical to feature_ids",
      fixed = TRUE,
      class = "micropraxis_argument_error"
    )
  })

  it("reports an internal error when auditing a count table with one feature", {
    mpd <- micropraxis(counts = test_counts())
    # Keep feature IDs consistent so only the two-feature invariant is violated.
    mpd$counts <- mpd$counts[, 1, drop = FALSE]
    attr(mpd, "micropraxis_feature_ids") <- colnames(mpd$counts)

    expect_error(
      object = audit_dataset(mpd),
      regexp = "counts must contain at least two features",
      class = "micropraxis_internal_error"
    )
  })
})

# The call names the public function the user called, so the error points at
# their code rather than at an internal helper.
describe("conditions name the user's call", {
  it("names micropraxis() when the counts are rejected up front", {
    error <- expect_error(
      micropraxis(counts = "not a matrix"),
      class = "micropraxis_argument_error"
    )

    expect_identical(object = error$call[[1]], expected = quote(micropraxis))
  })

  it("names micropraxis() when the built dataset fails validation", {
    counts <- matrix(
      c(1, -2, 3, 4),
      nrow = 2,
      dimnames = list(c("s1", "s2"), c("f1", "f2"))
    )

    error <- expect_error(
      micropraxis(counts = counts),
      regexp = "counts must not contain negative values",
      class = "micropraxis_argument_error"
    )

    expect_identical(object = error$call[[1]], expected = quote(micropraxis))
  })

  it("names micropraxis() when warning about rank-prefix taxonomy entries", {
    taxonomy <- test_taxonomy_data()
    taxonomy[2, "Genus"] <- "g__"

    warning <- expect_warning(
      micropraxis(counts = test_counts(), taxonomy = taxonomy),
      class = "micropraxis_warning"
    )

    expect_identical(object = warning$call[[1]], expected = quote(micropraxis))
  })

  it("names the generic when a method's input dataset fails validation", {
    x <- micropraxis(counts = test_counts())
    x$counts[1, 1] <- -1

    error <- expect_error(
      filter_features(x, where = c(TRUE, TRUE, FALSE)),
      regexp = "counts must not contain negative values",
      class = "micropraxis_argument_error"
    )

    expect_identical(
      object = error$call[[1]],
      expected = quote(filter_features)
    )
  })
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
    class = "micropraxis_argument_error"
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
      class = "micropraxis_argument_error"
    )
  })

  it("accepts a count table with only one sample", {
    counts <- matrix(
      c(1, 2, 3),
      nrow = 1,
      dimnames = list("sample_1", c("feature_1", "feature_2", "feature_3"))
    )

    x <- micropraxis(counts = counts)

    expect_identical(object = sample_ids(x), expected = "sample_1")
    expect_identical(object = x$counts, expected = counts)
  })
})

describe("printing", {
  it("prints a summary of the dataset", {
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

  it("returns the dataset invisibly", {
    x <- micropraxis(
      counts = matrix(
        c(10.0, 0.0, 5.0, 3.0),
        nrow = 2,
        ncol = 2,
        dimnames = list(c("sample_1", "sample_2"), c("asv_1", "asv_2"))
      )
    )

    capture.output(result <- expect_invisible(print(x)))
    expect_identical(object = result, expected = x)
  })
})

# Dropping empty samples and features ----------------------------------------

describe("dropping empty samples and features", {
  # 4 samples x 4 features. s3 is all-zero and f3 is all-zero.
  counts_with_empties <- function() {
    matrix(
      # fmt: skip
      c(
      # s1
      1, 2, 0, 3,
      # s2
      4, 0, 0, 5,
      # s3
      0, 0, 0, 0,
      # s4
      6, 7, 0, 8
    ),
      nrow = 4,
      byrow = TRUE,
      dimnames = list(paste0("s", 1:4), paste0("f", 1:4))
    )
  }

  sample_data_with_empties <- function() {
    data.frame(
      group = c("a", "b", "c", "d"),
      row.names = paste0("s", 1:4)
    )
  }

  taxonomy_with_empties <- function() {
    matrix(
      paste0("genus_", 1:4),
      ncol = 1,
      dimnames = list(paste0("f", 1:4), "Genus")
    )
  }

  counts_cleaned <- function() {
    counts_with_empties()[
      c("s1", "s2", "s4"),
      c("f1", "f2", "f4"),
      drop = FALSE
    ]
  }

  describe("micropraxis() with empty samples and features", {
    describe("when no drop flags are given", {
      it("errors on an all-zero sample and names drop_empty_samples", {
        counts <- counts_with_empties()
        counts["s1", "f3"] <- 1
        expect_error(
          object = micropraxis(counts),
          regexp = "drop_empty_samples",
          class = "micropraxis_argument_error"
        )
      })

      it("errors on an all-zero feature and names drop_empty_features", {
        counts <- counts_with_empties()
        counts["s3", c("f1", "f2", "f4")] <- 1
        expect_error(
          object = micropraxis(counts),
          regexp = "drop_empty_features",
          class = "micropraxis_argument_error"
        )
      })

      it("reports both kinds in one error", {
        error <- expect_error(
          object = micropraxis(counts_with_empties()),
          class = "micropraxis_argument_error"
        )
        expect_match(
          object = conditionMessage(error),
          regexp = "drop_empty_samples"
        )
        expect_match(
          object = conditionMessage(error),
          regexp = "drop_empty_features"
        )
      })
    })

    describe("when opting in to dropping", {
      it("drops the empty feature from counts, ids, and taxonomy", {
        counts <- counts_with_empties()
        counts["s3", c("f1", "f2", "f4")] <- 1
        x <- micropraxis(
          counts,
          taxonomy = taxonomy_with_empties(),
          drop_empty_features = TRUE
        )
        expect_equal(object = feature_ids(x), expected = c("f1", "f2", "f4"))
        expect_equal(
          object = colnames(x$counts),
          expected = c("f1", "f2", "f4")
        )
        expect_equal(
          object = rownames(x$taxonomy),
          expected = c("f1", "f2", "f4")
        )
        expect_equal(object = sample_ids(x), expected = paste0("s", 1:4))
      })

      it("drops the empty sample from counts, ids, and sample_data", {
        counts <- counts_with_empties()
        counts["s1", "f3"] <- 1
        x <- micropraxis(
          counts,
          sample_data = sample_data_with_empties(),
          drop_empty_samples = TRUE
        )
        expect_equal(object = sample_ids(x), expected = c("s1", "s2", "s4"))
        expect_equal(object = x$sample_data$group, expected = c("a", "b", "d"))
        expect_equal(object = feature_ids(x), expected = paste0("f", 1:4))
      })

      it("still errors on samples when only features are opted in", {
        expect_error(
          object = micropraxis(
            counts_with_empties(),
            drop_empty_features = TRUE
          ),
          regexp = "drop_empty_samples",
          class = "micropraxis_argument_error"
        )
      })

      it("still errors on features when only samples are opted in", {
        expect_error(
          object = micropraxis(
            counts_with_empties(),
            drop_empty_samples = TRUE
          ),
          regexp = "drop_empty_features",
          class = "micropraxis_argument_error"
        )
      })

      it("equals construction from the hand-cleaned table", {
        dropped <- micropraxis(
          counts_with_empties(),
          sample_data = sample_data_with_empties(),
          taxonomy = taxonomy_with_empties(),
          drop_empty_samples = TRUE,
          drop_empty_features = TRUE
        )
        cleaned <- micropraxis(
          counts_cleaned(),
          sample_data = sample_data_with_empties()[
            c("s1", "s2", "s4"),
            ,
            drop = FALSE
          ],
          taxonomy = taxonomy_with_empties()[
            c("f1", "f2", "f4"),
            ,
            drop = FALSE
          ]
        )
        expect_equal_ignoring(
          object = dropped,
          expected = cleaned,
          attributes = "micropraxis_provenance"
        )
      })

      it("matches the flags-FALSE object when there is nothing to drop", {
        with_flags <- micropraxis(
          test_counts(),
          drop_empty_samples = TRUE,
          drop_empty_features = TRUE
        )
        without_flags <- micropraxis(test_counts())
        expect_equal_ignoring(
          object = with_flags,
          expected = without_flags,
          attributes = "micropraxis_provenance"
        )
      })

      it("subsets a taxonomy supplied as a data frame", {
        counts <- counts_with_empties()
        counts["s3", c("f1", "f2", "f4")] <- 1
        taxonomy <- as.data.frame(taxonomy_with_empties())
        x <- micropraxis(
          counts,
          taxonomy = taxonomy,
          drop_empty_features = TRUE
        )
        expect_equal(
          object = x$taxonomy,
          # The validator stores taxonomy as a matrix.
          expected = as.matrix(taxonomy[c("f1", "f2", "f4"), , drop = FALSE])
        )
      })

      it("returns an object that passes audit_dataset with the new counts", {
        x <- micropraxis(
          counts_with_empties(),
          drop_empty_samples = TRUE,
          drop_empty_features = TRUE
        )
        expect_no_error(audit_dataset(x))
        expect_equal(object = sample_count(x), expected = 3)
        expect_equal(object = feature_count(x), expected = 3)
      })
    })

    describe("minimum sizes after dropping", {
      it("errors when fewer than two features would remain", {
        counts <- matrix(
          c(1, 0, 0, 2, 0, 0),
          nrow = 2,
          byrow = TRUE,
          dimnames = list(c("s1", "s2"), c("f1", "f2", "f3"))
        )
        expect_error(
          object = micropraxis(counts, drop_empty_features = TRUE),
          regexp = "only 1 remain",
          class = "micropraxis_argument_error"
        )
      })

      it("errors when every sample is empty", {
        counts <- matrix(
          0,
          nrow = 2,
          ncol = 2,
          dimnames = list(c("s1", "s2"), c("f1", "f2"))
        )
        expect_error(
          object = micropraxis(
            counts,
            drop_empty_samples = TRUE,
            drop_empty_features = TRUE
          ),
          regexp = "all samples are empty",
          class = "micropraxis_argument_error"
        )
      })

      it("errors when every feature is empty", {
        counts <- matrix(
          0,
          nrow = 2,
          ncol = 2,
          dimnames = list(c("s1", "s2"), c("f1", "f2"))
        )
        expect_error(
          object = micropraxis(
            counts,
            drop_empty_samples = TRUE,
            drop_empty_features = TRUE
          ),
          regexp = "all features are empty",
          class = "micropraxis_argument_error"
        )
      })

      it("succeeds when exactly two features remain", {
        counts <- matrix(
          c(1, 2, 0, 3, 4, 0),
          nrow = 2,
          byrow = TRUE,
          dimnames = list(c("s1", "s2"), c("f1", "f2", "f3"))
        )
        x <- micropraxis(counts, drop_empty_features = TRUE)
        expect_equal(object = feature_count(x), expected = 2)
      })
    })

    describe("taxonomy alignment when dropping features", {
      it("reorders the taxonomy first, so the right rows are dropped", {
        counts <- counts_with_empties()
        counts["s3", c("f1", "f2", "f4")] <- 1
        taxonomy <- taxonomy_with_empties()[
          c("f4", "f3", "f2", "f1"),
          ,
          drop = FALSE
        ]
        x <- suppressMessages(
          micropraxis(
            counts,
            taxonomy = taxonomy,
            drop_empty_features = TRUE
          )
        )
        expect_equal(
          object = x$taxonomy[, "Genus"],
          expected = c(f1 = "genus_1", f2 = "genus_2", f4 = "genus_4")
        )
      })

      it("errors when taxonomy features do not match the feature IDs", {
        counts <- counts_with_empties()
        counts["s3", c("f1", "f2", "f4")] <- 1
        taxonomy <- taxonomy_with_empties()
        rownames(taxonomy) <- c("f1", "f2", "f3", "other")
        expect_error(
          object = micropraxis(
            counts,
            taxonomy = taxonomy,
            drop_empty_features = TRUE
          ),
          regexp = "feature IDs specified in rownames of taxonomy and counts",
          class = "micropraxis_argument_error"
        )
      })

      it("errors when taxonomy has no row names", {
        counts <- counts_with_empties()
        counts["s3", c("f1", "f2", "f4")] <- 1
        taxonomy <- taxonomy_with_empties()
        rownames(taxonomy) <- NULL
        expect_error(
          object = micropraxis(
            counts,
            taxonomy = taxonomy,
            drop_empty_features = TRUE
          ),
          regexp = "must be named",
          class = "micropraxis_argument_error"
        )
      })
    })

    describe("flag validation", {
      it("rejects NA for drop_empty_samples", {
        expect_error(
          object = micropraxis(test_counts(), drop_empty_samples = NA),
          regexp = "drop_empty_samples",
          class = "micropraxis_argument_error"
        )
      })

      it("rejects NA for drop_empty_features", {
        expect_error(
          object = micropraxis(test_counts(), drop_empty_features = NA),
          regexp = "drop_empty_features",
          class = "micropraxis_argument_error"
        )
      })

      it("rejects a string for drop_empty_samples", {
        expect_error(
          object = micropraxis(test_counts(), drop_empty_samples = "yes"),
          regexp = "drop_empty_samples",
          class = "micropraxis_argument_error"
        )
      })

      it("rejects a string for drop_empty_features", {
        expect_error(
          object = micropraxis(test_counts(), drop_empty_features = "yes"),
          regexp = "drop_empty_features",
          class = "micropraxis_argument_error"
        )
      })

      it("rejects a length-2 logical for drop_empty_samples", {
        expect_error(
          object = micropraxis(
            test_counts(),
            drop_empty_samples = c(TRUE, FALSE)
          ),
          regexp = "drop_empty_samples",
          class = "micropraxis_argument_error"
        )
      })

      it("rejects a length-2 logical for drop_empty_features", {
        expect_error(
          object = micropraxis(
            test_counts(),
            drop_empty_features = c(TRUE, FALSE)
          ),
          regexp = "drop_empty_features",
          class = "micropraxis_argument_error"
        )
      })
    })

    describe("provenance", {
      it("records the flags as TRUE and the original inputs when dropping", {
        x <- micropraxis(
          counts_with_empties(),
          sample_data = sample_data_with_empties(),
          drop_empty_samples = TRUE,
          drop_empty_features = TRUE
        )
        arguments <- provenance(x)[[1]]$arguments
        expect_true(arguments$drop_empty_samples)
        expect_true(arguments$drop_empty_features)
        # The original counts are in the arguments, NOT the filtered ones
        expect_equal(
          object = arguments$counts,
          expected = counts_with_empties()
        )
        expect_equal(
          object = arguments$sample_data,
          expected = sample_data_with_empties()
        )
        expect_equal(object = nrow(x$counts), expected = 3)
      })
    })
  })

  describe("subset_dataset()", {
    full_dataset <- function() {
      micropraxis(
        test_counts(),
        sample_data = test_sample_data(),
        taxonomy = test_taxonomy_data()
      )
    }

    it("subsets counts, sample_data, taxonomy, and ids consistently", {
      y <- subset_dataset(
        full_dataset(),
        keep_samples = c(FALSE, TRUE),
        keep_features = c(TRUE, FALSE, TRUE)
      )
      expect_equal(object = sample_ids(y), expected = "sample_2")
      expect_equal(object = feature_ids(y), expected = c("asv_1", "asv_3"))
      expect_equal(object = dim(y$counts), expected = c(1, 2))
      expect_equal(object = rownames(y$sample_data), expected = "sample_2")
      expect_equal(
        object = rownames(y$taxonomy),
        expected = c("asv_1", "asv_3")
      )
    })

    it("works with a NULL taxonomy", {
      x <- micropraxis(test_counts(), sample_data = test_sample_data())
      y <- subset_dataset(
        x,
        keep_samples = c(TRUE, TRUE),
        keep_features = c(TRUE, FALSE, TRUE)
      )
      expect_null(y$taxonomy)
      expect_equal(object = feature_ids(y), expected = c("asv_1", "asv_3"))
    })

    it("returns an equal dataset for all-TRUE keep vectors", {
      x <- full_dataset()
      y <- subset_dataset(
        x,
        keep_samples = c(TRUE, TRUE),
        keep_features = c(TRUE, TRUE, TRUE)
      )
      expect_equal(object = y, expected = x)
    })

    it("leaves state and provenance unchanged", {
      x <- full_dataset()
      y <- subset_dataset(
        x,
        keep_samples = c(TRUE, TRUE),
        keep_features = c(TRUE, FALSE, TRUE)
      )
      expect_identical(
        object = attr(y, "micropraxis_state", exact = TRUE),
        expected = attr(x, "micropraxis_state", exact = TRUE)
      )
      expect_identical(object = provenance(y), expected = provenance(x))
    })
  })
})
