# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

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

  describe("selecting features", {
    it("updates feature IDs, doesn't touch sample and tax IDs", {
      x <- test_micropraxis_object()

      result <- select_features(
        x,
        keep = c("Feature_2", "Feature_5")
      )

      expect_identical(
        object = feature_ids(result),
        expected = c("Feature_2", "Feature_5")
      )
      expect_identical(
        object = sample_ids(result),
        expected = paste0("Sample_", 1:4)
      )
      expect_identical(
        object = rownames(result$taxonomy),
        expected = c("Feature_2", "Feature_5")
      )
      expect_identical(
        object = colnames(result$taxonomy),
        expected = c("Phylum", "Genus", "Species")
      )
    })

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

      expect_equal_ignoring(
        actual,
        expected,
        attributes = "micropraxis_provenance"
      )
    })

    it("works with feature indices", {
      x <- test_micropraxis_object()

      actual <- select_features(x, c(1, 3))

      expected <- micropraxis(
        counts = test_count_table()[, c(1, 3)],
        sample_data = test_sample_data(),
        taxonomy = test_taxonomy()[c(1, 3), ]
      )

      expect_equal_ignoring(
        actual,
        expected,
        attributes = "micropraxis_provenance"
      )
    })

    it("gives the same result with indices and IDs", {
      x <- test_micropraxis_object()

      expect_equal_ignoring(
        select_features(x, c("Feature_1", "Feature_3")),
        select_features(x, c(1, 3)),
        attributes = "micropraxis_provenance"
      )
    })

    it("keeps features in dataset order regardless of the order of keep", {
      x <- test_micropraxis_object()

      expect_identical(
        object = feature_ids(select_features(x, c("Feature_3", "Feature_1"))),
        expected = c("Feature_1", "Feature_3")
      )
      expect_identical(
        object = feature_ids(select_features(x, c(3, 1))),
        expected = c("Feature_1", "Feature_3")
      )
    })

    it("fails when only one feature ID is selected", {
      x <- test_micropraxis_object()

      expect_error(
        select_features(x, "Feature_5"),
        regexp = "at least two features are required",
        class = "micropraxis_argument_error"
      )
    })

    it("fails when only one feature index is selected", {
      x <- test_micropraxis_object()

      expect_error(
        select_features(x, 5),
        regexp = "at least two features are required",
        class = "micropraxis_argument_error"
      )
    })

    it("works if no taxonomy info is present", {
      x <- micropraxis(
        counts = test_count_table(),
        sample_data = test_sample_data()
      )

      actual <- select_features(
        x,
        keep = c("Feature_1", "Feature_3", "Feature_4", "Feature_6")
      )

      expected <- micropraxis(
        counts = test_count_table()[, c(1, 3, 4, 6), drop = FALSE],
        sample_data = test_sample_data()
      )

      expect_equal_ignoring(
        actual,
        expected,
        attributes = "micropraxis_provenance"
      )
    })

    it("works if no sample data are present", {
      x <- micropraxis(
        counts = test_count_table(),
        taxonomy = test_taxonomy()
      )

      actual <- select_features(
        x,
        keep = c("Feature_1", "Feature_3", "Feature_4", "Feature_6")
      )

      expected <- micropraxis(
        counts = test_count_table()[, c(1, 3, 4, 6), drop = FALSE],
        taxonomy = test_taxonomy()[c(1, 3, 4, 6), , drop = FALSE]
      )

      expect_equal_ignoring(
        actual,
        expected,
        attributes = "micropraxis_provenance"
      )
    })

    describe("things that cause it to fail", {
      it("only accepts character or integer type arguments", {
        x <- test_micropraxis_object()

        expect_error(
          select_features(x, c(TRUE, FALSE)),
          class = "micropraxis_argument_error"
        )

        expect_error(
          # Can't "select" with a function
          select_features(x, function(feature) {
            abundance_in_spain <- feature[x$sample_data$Location %in% "Spain"]
            sum(abundance_in_spain) > 50
          }),
          class = "micropraxis_argument_error"
        )
      })

      it("fails if user passes a mixture of integer indices and IDs", {
        x <- test_micropraxis_object()

        expect_error(
          select_features(x, c(1, "Feature_3")),
          class = "micropraxis_argument_error"
        )
      })

      describe("selecting features that don't exist", {
        x <- test_micropraxis_object()

        it("fails if you try to select a only a feature that doesn't exist (by name)", {
          expect_error(
            select_features(x, "Feature_Whatever"),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if you try to select a only a feature that doesn't exist (by index)", {
          expect_error(
            select_features(x, 57),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if you try to select a good feature with a bad one (by name)", {
          expect_error(
            select_features(x, c("Feature_1", "Feature_Whatever")),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if you try to select a good feature with a bad one (by index)", {
          expect_error(
            select_features(x, c(1, 57)),
            class = "micropraxis_argument_error"
          )
        })
      })

      it("fails if the user tries to remove all features", {
        x <- test_micropraxis_object()

        expect_error(
          x |> select_features(character(0)),
          class = "micropraxis_argument_error"
        )
      })

      it("fails if there are NAs in the list of features to keep", {
        x <- test_micropraxis_object()

        expect_error(
          select_features(x, c("Feature_1", NA, "Feature_3")),
          class = "micropraxis_argument_error"
        )
      })

      it("names 'keep' when given a logical vector", {
        expect_error(
          select_features(test_micropraxis_object(), c(TRUE, FALSE)),
          regexp = "'keep' must be a character or numeric vector",
          class = "micropraxis_argument_error"
        )
      })

      # R would read a negative index as "everything except"; select_features
      # only ever lists what to retain.
      it("fails with negative indices", {
        expect_error(
          select_features(test_micropraxis_object(), -2),
          regexp = "negative indices: -2",
          class = "micropraxis_argument_error"
        )
      })

      it("fails with a mixture of positive and negative indices", {
        expect_error(
          select_features(test_micropraxis_object(), c(1, -2)),
          regexp = "negative indices: -2",
          class = "micropraxis_argument_error"
        )
      })

      it("fails with an index of zero", {
        expect_error(
          select_features(test_micropraxis_object(), c(0, 1, 3)),
          regexp = "whole numbers of at least 1: 0",
          class = "micropraxis_argument_error"
        )
      })

      it("fails with a fractional index", {
        expect_error(
          select_features(test_micropraxis_object(), c(1, 2.7)),
          regexp = "whole numbers of at least 1: 2.7",
          class = "micropraxis_argument_error"
        )
      })

      it("fails if user passes in the same feature ID more than once", {
        expect_error(
          select_features(
            test_micropraxis_object(),
            c("Feature_1", "Feature_1", "Feature_3")
          ),
          regexp = "duplicate values: Feature_1",
          class = "micropraxis_argument_error"
        )
      })

      it("fails if user passes in the same feature index more than once", {
        expect_error(
          select_features(test_micropraxis_object(), c(1, 1, 3)),
          regexp = "duplicate values: 1",
          class = "micropraxis_argument_error"
        )
      })
    })

    describe("things that cause it to warn users about stuff", {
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
    })

    describe("provenance", {
      it("extends the provenance chain", {
        nsamples <- 2
        nfeatures <- 6
        x <- micropraxis(
          counts = matrix(
            1,
            nrow = nsamples,
            ncol = nfeatures,
            dimnames = list(
              Samples = paste0("sample_", seq_len(nsamples)),
              Features = paste0("feature_", seq_len(nfeatures))
            )
          )
        )

        result <- select_features(
          x,
          keep = c("feature_1", "feature_3", "feature_4", "feature_6")
        )
        expect_length(provenance(result), 2)
        expect_provenance_step(
          result,
          step = "select_features",
          arguments = list(
            keep = c("feature_1", "feature_3", "feature_4", "feature_6"),
            drop_empty_samples = TRUE
          )
        )

        result <- select_features(result, keep = 2:4)
        expect_length(provenance(result), 3)
        expect_provenance_step(
          result,
          step = "select_features",
          arguments = list(keep = 2:4, drop_empty_samples = TRUE)
        )

        result <- select_features(
          result,
          keep = c("feature_4", "feature_6")
        )
        expect_length(provenance(result), 4)
        expect_provenance_step(
          result,
          step = "select_features",
          arguments = list(
            keep = c("feature_4", "feature_6"),
            drop_empty_samples = TRUE
          )
        )
      })
    })

    describe("state", {
      it("keeps the state of the input", {
        x <- test_micropraxis_object() |>
          group_features_by_taxonomy(level = "Phylum")

        result <- select_features(x, keep = c("Phylum_1", "Phylum_3"))

        expect_identical(
          object = attr(result, "micropraxis_state", exact = TRUE),
          expected = attr(x, "micropraxis_state", exact = TRUE)
        )
      })
    })
  })

  describe("drop_empty_samples", {
    describe("drop_empty_samples is FALSE", {
      it("throws if removing any feature leaves any samples with zero observations", {
        x <- micropraxis(
          counts = matrix(
            # fmt: skip
            c(
              0, 1, 1, 1, # feature 1
              0, 1, 1, 1, # feature 2
              1, 1, 1, 1 # feature 3
            ),
            nrow = 4,
            ncol = 3,
            dimnames = list(
              Samples = paste0("Sample_", 1:4),
              Features = paste0("Feature_", 1:3)
            )
          )
        )

        expect_error(
          select_features(x, c(1, 2), drop_empty_samples = FALSE),
          class = "micropraxis_argument_error"
        )
      })
    })

    describe("drop_empty_samples is TRUE", {
      sample_ids <- paste0("Sample_", seq_len(5))
      feature_ids <- paste0("Feature_", seq_len(4))
      counts <- matrix(
        # fmt: skip
        c(
        # sample 1
        1, 1, 0, 0,
        # sample 2
        1, 1, 0, 0,
        # sample 3
        0, 0, 1, 1,
        # sample 4
        0, 0, 1, 1,
        # sample 5
        0, 0, 1, 1
      ),
        nrow = 5,
        ncol = 4,
        byrow = TRUE,
        dimnames = list(
          Samples = sample_ids,
          Features = feature_ids
        )
      )

      sample_data <- data.frame(
        Group = c("A", "A", "A", "B", "B"),
        row.names = sample_ids
      )

      taxonomy <- data.frame(
        Phylum = c("P1", "P1", "P2", "P2"),
        row.names = feature_ids
      )

      x <- micropraxis(counts, sample_data, taxonomy)

      it("drops any features if removing samples causes them to drop out", {
        result <- x |>
          select_features(3:4, drop_empty_samples = TRUE)

        expected <- micropraxis(
          counts = counts[3:5, 3:4, drop = FALSE],
          sample_data = sample_data[3:5, , drop = FALSE],
          taxonomy = taxonomy[3:4, , drop = FALSE]
        )

        expect_equal_ignoring(
          result,
          expected,
          attributes = "micropraxis_provenance"
        )
      })

      it("gives the same result as removing the first two samples for this example", {
        expect_equal_ignoring(
          object = select_features(
            x,
            3:4,
            drop_empty_samples = TRUE
          ),
          expected = select_samples(
            x,
            3:5,
            drop_empty_features = TRUE
          ),
          attributes = "micropraxis_provenance"
        )
      })
    })

    it("rejects a drop_empty_samples that is not a single TRUE or FALSE", {
      expect_error(
        object = select_features(
          test_micropraxis_object(),
          keep = 1:3,
          drop_empty_samples = NA
        ),
        regexp = "drop_empty_samples",
        class = "micropraxis_argument_error"
      )
    })
  })

  describe("data type", {
    it("rejects CLR data", {
      expect_error(
        object = select_features(test_dataset_clr(), keep = 1:2),
        class = "micropraxis_state_error"
      )
    })
  })
})
