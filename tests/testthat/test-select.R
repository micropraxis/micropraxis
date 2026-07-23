describe("selecting", {
  test_sample_data <- function() {
    data.frame(
      Location = c("Spain", "Portugal", NA_character_, "Spain"),
      Season = c("Summer", "Winter", NA_character_, "Winter"),
      row.names = paste0("Sample_", c(1, 2, 3, 4)),
      stringsAsFactors = FALSE
    )
  }

  test_count_table <- function() {
    nsamples <- 4
    nfeatures <- 6
    matrix(
      # fmt: skip
      c(
        1, 2, 3, 4,                    # feature 1 (sum 10)
        10, 20, 30, 40,                # feature 2 (sum 100)
        100, 200, 300, 400,            # feature 3 (sum 1000)
        1000, 2000, 3000, 4000,        # feature 4 (sum 10000)
        10000, 20000, 30000, 40000,    # feature 5 (sum 100000)
        100000, 200000, 300000, 400000 # feature 5 (sum 1000000)
      ),
      nsamples,
      nfeatures,
      byrow = FALSE,
      dimnames = list(
        Samples = paste0("Sample_", seq_len(nsamples)),
        Features = paste0("Feature_", seq_len(nfeatures))
      )
    )
  }

  test_taxonomy <- function() {
    taxonomy <- data.frame(
      Phylum = c(
        "Phylum_1",
        "Phylum_1",
        "Phylum_1",
        "Phylum_2",
        "Phylum_2",
        "Phylum_3"
      ),
      Genus = c(
        "Genus_1",
        "Genus_1",
        "Genus_2",
        "Genus_3",
        "Genus_4",
        "Genus_5"
      ),
      Species = paste0("Species_", 1:6),
      row.names = paste0("Feature_", seq_len(6))
    )
  }

  test_micropraxis_object <- function() {
    micropraxis(
      counts = test_count_table(),
      sample_data = test_sample_data(),
      taxonomy = test_taxonomy()
    )
  }

  # TODO: what about negative indices?
  # TODO: what about arg list that is longer than the number of things?
  # TODO: what if user passes bad indices like 2.5?
  # TODO: fails if user passes in more values than samples/features

  describe("selecting features", {
    it("doesn't change the original object", {
      x <- test_micropraxis_object()

      y <- select_features(x, c("Feature_1", "Feature_3"))

      expect_equal(x, test_micropraxis_object())
    })

    it("works with feature IDs", {
      x <- test_micropraxis_object()

      actual <- select_features(x, c("Feature_1", "Feature_3"))

      expected <- micropraxis(
        counts = test_count_table()[, c(1, 3)],
        sample_data = test_sample_data(),
        taxonomy = test_taxonomy()[c(1, 3), ]
      )

      expect_equal(actual, expected)
    })

    it("works with feature indices", {
      x <- test_micropraxis_object()

      actual <- select_features(x, c(1, 3))

      expected <- micropraxis(
        counts = test_count_table()[, c(1, 3)],
        sample_data = test_sample_data(),
        taxonomy = test_taxonomy()[c(1, 3), ]
      )

      expect_equal(actual, expected)
    })

    it("gives the same result with indices and IDs", {
      x <- test_micropraxis_object()

      expect_equal(
        select_features(x, c("Feature_1", "Feature_3")),
        select_features(x, c(1, 3))
      )
    })

    it("works when only one feature is selected", {
      x <- test_micropraxis_object()

      expected <- micropraxis(
        counts = test_count_table()[, 5, drop = FALSE],
        sample_data = test_sample_data(),
        taxonomy = test_taxonomy()[5, , drop = FALSE]
      )

      actual <- select_features(x, "Feature_5")

      expect_equal(actual, expected)
    })

    it("works if no taxonomy info is present", {})
    it("works if no sample data are present", {})

    describe("things that cause it to fail", {
      it("only accepts character or integer type arguments", {
        x <- test_micropraxis_object()

        expect_error(
          select_features(x, c(TRUE, FALSE)),
          class = "micropraxis_assertion_error"
        )

        expect_error(
          # Can't "select" with a function
          select_features(x, function(feature) {
            abundance_in_spain <- feature[sample_data(x)$Location %in% "Spain"]
            sum(abundance_in_spain) > 50
          }),
          class = "micropraxis_assertion_error"
        )
      })

      it("fails if user passes a mixture of integer indices and IDs", {
        x <- test_micropraxis_object()

        expect_error(
          select_features(x, c(1, "Feature_3")),
          class = "micropraxis_assertion_error"
        )
      })

      describe("selecting features that don't exist", {
        x <- test_micropraxis_object()

        it("fails if you try to select a only a feature that doesn't exist (by name)", {
          expect_error(
            select_features(x, "Feature_Whatever"),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if you try to select a only a feature that doesn't exist (by index)", {
          expect_error(
            select_features(x, 57),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if you try to select a good feature with a bad one (by name)", {
          expect_error(
            select_features(x, c("Feature_1", "Feature_Whatever")),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if you try to select a good feature with a bad one (by index)", {
          expect_error(
            select_features(x, c(1, 57)),
            class = "micropraxis_assertion_error"
          )
        })
      })

      it("fails if the user tries to remove all features", {
        x <- test_micropraxis_object()

        expect_error(
          x |> select_features(character(0)),
          class = "micropraxis_assertion_error"
        )
      })

      it("fails if there are NAs in the list of features to keep", {
        x <- test_micropraxis_object()

        expect_error(
          select_features(x, c("Feature_1", NA, "Feature_3")),
          class = "micropraxis_assertion_error"
        )
      })

      it("fails with a mixture of positive and negative indices", {})
    })

    describe("things that cause it to warn users about stuff", {
      it("warns if user passes in the same feature ID more than once", {
        x <- test_micropraxis_object()

        tmp <- environment()

        expect_warning(
          tmp$actual <- select_features(
            x,
            c("Feature_1", "Feature_1", "Feature_3")
          ),
          class = "micropraxis_warning"
        )

        expect_equal(
          tmp$actual,
          select_features(x, c("Feature_1", "Feature_3"))
        )
      })

      it("warns if user passes in the same feature index more than once", {
        x <- test_micropraxis_object()

        tmp <- environment()

        expect_warning(
          tmp$actual <- select_features(
            x,
            c(1, 1, 3)
          ),
          class = "micropraxis_warning"
        )

        expect_equal(tmp$actual, select_features(x, c(1, 3)))
      })

      it("warns if the user tries to select all features by name", {
        x <- test_micropraxis_object()

        expect_warning(
          x |> select_features(paste0("Feature_", 1:6)),
          class = "micropraxis_warning"
        )
      })

      it("warns if the user tries to select all features by index", {
        x <- test_micropraxis_object()

        expect_warning(
          x |> select_features(1:6),
          class = "micropraxis_warning"
        )
      })

      it("warns if removing any feature leaves any samples with zero observations", {
        x <- micropraxis(
          counts = matrix(
            # fmt: skip
            c(
              0, 1, 1, 1, # feature 1 (sum 10)
              1, 1, 1, 1 # feature 2 (sum 100)
            ),
            nrow = 4,
            ncol = 2,
            dimnames = list(
              Samples = paste0("Sample_", 1:4),
              Features = paste0("Feature_", 1:2)
            )
          )
        )

        tmp <- environment()
        expect_warning(
          tmp$actual <- select_features(x, 1),
          class = "micropraxis_warning"
        )

        expected <- micropraxis(
          counts = matrix(
            c(0, 1, 1, 1),
            nrow = 4,
            ncol = 1,
            dimnames = list(
              Samples = paste0("Sample_", 1:4),
              Features = paste0("Feature_", 1)
            )
          )
        )

        expect_equal(tmp$actual, expected)
      })
    })

    describe("provenance", {})

    describe("state", {})
  })

  describe("selecting samples", {
    it("doesn't change the original object", {
      x <- test_micropraxis_object()

      y <- select_samples(x, c("Sample_1", "Sample_3"))

      expect_equal(x, test_micropraxis_object())
    })

    it("works with sample IDs", {
      x <- test_micropraxis_object()

      actual <- select_samples(x, c("Sample_1", "Sample_3"))

      expected <- micropraxis(
        counts = test_count_table()[c(1, 3), , drop = FALSE],
        sample_data = test_sample_data()[c(1, 3), , drop = FALSE],
        taxonomy = test_taxonomy()
      )

      expect_equal(actual, expected)
    })

    it("works with sample indices", {
      x <- test_micropraxis_object()

      actual <- select_samples(x, c(1, 3))

      expected <- micropraxis(
        counts = test_count_table()[c(1, 3), , drop = FALSE],
        sample_data = test_sample_data()[c(1, 3), , drop = FALSE],
        taxonomy = test_taxonomy()
      )

      expect_equal(actual, expected)
    })

    it("gives the same result with indices and IDs", {
      x <- test_micropraxis_object()

      expect_equal(
        select_samples(x, c("Sample_1", "Sample_3")),
        select_samples(x, c(1, 3))
      )
    })

    it("works when only one sample is selected", {
      x <- test_micropraxis_object()

      expected <- micropraxis(
        counts = test_count_table()[3, , drop = FALSE],
        sample_data = test_sample_data()[3, , drop = FALSE],
        taxonomy = test_taxonomy()
      )

      actual <- select_samples(x, "Sample_3")

      expect_equal(actual, expected)
    })

    it("works if no taxonomy info is present", {})

    describe("things that cause it to fail", {
      it("only accepts character or integer type arguments", {
        x <- test_micropraxis_object()

        expect_error(
          select_samples(x, c(TRUE, FALSE)),
          class = "micropraxis_assertion_error"
        )

        expect_error(
          # Can't "select" with a function
          select_samples(x, function(anything) TRUE),
          class = "micropraxis_assertion_error"
        )
      })

      it("fails if user passes a mixture of integer indices and IDs", {
        x <- test_micropraxis_object()

        expect_error(
          select_samples(x, c(1, "Sample_3")),
          class = "micropraxis_assertion_error"
        )
      })

      describe("selecting samples that don't exist", {
        x <- test_micropraxis_object()

        it("fails if you try to select a only a sample that doesn't exist (by name)", {
          expect_error(
            select_samples(x, "Sample_Whatever"),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if you try to select a only a sample that doesn't exist (by index)", {
          expect_error(
            select_samples(x, 57),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if you try to select a good sample with a bad one (by name)", {
          expect_error(
            select_samples(x, c("Sample_1", "Sample_Whatever")),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if you try to select a good sample with a bad one (by index)", {
          expect_error(
            select_samples(x, c(1, 57)),
            class = "micropraxis_assertion_error"
          )
        })
      })

      it("fails if the user tries to remove all samples", {
        x <- test_micropraxis_object()

        expect_error(
          # Kinda weird, but stuff like this can happen if a user passes in a
          # variable or something and it turns out to be empty and they didn't
          # realize it.
          x |> select_samples(character(0)),
          class = "micropraxis_assertion_error"
        )
      })

      it("fails if there are NAs in the list of samples to keep", {
        x <- test_micropraxis_object()

        expect_error(
          select_samples(x, c("Sample_1", NA, "Sample_3")),
          class = "micropraxis_assertion_error"
        )
      })

      it("fails with a mixture of positive and negative indices", {})
    })

    describe("things that cause it to warn users about stuff", {
      it("warns if user passes in the same sample ID more than once", {
        x <- test_micropraxis_object()

        tmp <- environment()

        expect_warning(
          tmp$actual <- select_samples(
            x,
            c("Sample_1", "Sample_1", "Sample_3")
          ),
          class = "micropraxis_warning"
        )

        expect_equal(tmp$actual, select_samples(x, c("Sample_1", "Sample_3")))
      })

      it("warns if user passes in the same sample index more than once", {
        x <- test_micropraxis_object()

        tmp <- environment()

        expect_warning(
          tmp$actual <- select_samples(x, c(1, 1, 3)),
          class = "micropraxis_warning"
        )

        expect_equal(tmp$actual, select_samples(x, c(1, 3)))
      })

      it("warns if the user tries to select all samples by name", {
        x <- test_micropraxis_object()

        expect_warning(
          x |> select_samples(paste0("Sample_", 1:4)),
          class = "micropraxis_warning"
        )
      })

      it("warns if the user tries to select all samples by index", {
        x <- test_micropraxis_object()

        expect_warning(
          x |> select_samples(1:4),
          class = "micropraxis_warning"
        )
      })

      it("warns if removing any sample leaves any features with zero observations", {
        x <- micropraxis(
          counts = matrix(
            # fmt: skip
            c(
              0, 0, 1, 1, # feature 1
              1, 1, 1, 1 # feature 2
            ),
            nrow = 4,
            ncol = 2,
            dimnames = list(
              Samples = paste0("Sample_", 1:4),
              Features = paste0("Feature_", 1:2)
            )
          )
        )

        tmp <- environment()
        expect_warning(
          tmp$actual <- select_samples(x, 1:2),
          class = "micropraxis_warning"
        )

        expected <- micropraxis(
          counts = matrix(
            # fmt: skip
            c(
              0, 0, # feature 1
              1, 1  # feature 2
            ),
            nrow = 2,
            ncol = 2,
            dimnames = list(
              Samples = paste0("Sample_", 1:2),
              Features = paste0("Feature_", 1:2)
            )
          )
        )

        expect_equal(tmp$actual, expected)
      })
    })

    describe("provenance", {})

    describe("state", {})
  })
})
