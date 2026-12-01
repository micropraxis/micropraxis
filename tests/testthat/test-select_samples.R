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

  describe("selecting samples", {
    it("updates sample IDs, doesn't touch feature and tax IDs", {
      x <- test_micropraxis_object()

      result <- select_samples(
        x,
        keep = c("Sample_2", "Sample_4")
      )

      expect_identical(
        object = sample_ids(result),
        expected = c("Sample_2", "Sample_4")
      )
      expect_identical(
        object = feature_ids(result),
        expected = paste0("Feature_", 1:6)
      )
      expect_identical(
        object = rownames(result$taxonomy),
        expected = paste0("Feature_", 1:6)
      )
      expect_identical(
        object = colnames(result$taxonomy),
        expected = c("Phylum", "Genus", "Species")
      )
    })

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

      expect_equal_ignoring(
        actual,
        expected,
        attributes = "micropraxis_provenance"
      )
    })

    it("works with sample indices", {
      x <- test_micropraxis_object()

      actual <- select_samples(x, c(1, 3))

      expected <- micropraxis(
        counts = test_count_table()[c(1, 3), , drop = FALSE],
        sample_data = test_sample_data()[c(1, 3), , drop = FALSE],
        taxonomy = test_taxonomy()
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
        select_samples(x, c("Sample_1", "Sample_3")),
        select_samples(x, c(1, 3)),
        attributes = "micropraxis_provenance"
      )
    })

    it("keeps samples in dataset order regardless of the order of keep", {
      x <- test_micropraxis_object()

      expect_identical(
        object = sample_ids(select_samples(x, c("Sample_3", "Sample_1"))),
        expected = c("Sample_1", "Sample_3")
      )
      expect_identical(
        object = sample_ids(select_samples(x, c(3, 1))),
        expected = c("Sample_1", "Sample_3")
      )
    })

    it("works when only one sample is selected", {
      x <- test_micropraxis_object()

      actual <- select_samples(x, "Sample_3")

      expected <- micropraxis(
        counts = test_count_table()[3, , drop = FALSE],
        sample_data = test_sample_data()[3, , drop = FALSE],
        taxonomy = test_taxonomy()
      )

      expect_equal_ignoring(
        actual,
        expected,
        attributes = "micropraxis_provenance"
      )
    })

    it("works if no taxonomy info is present", {
      x <- micropraxis(
        counts = test_count_table(),
        sample_data = test_sample_data()
      )

      actual <- select_samples(x, keep = c("Sample_1", "Sample_4"))

      expected <- micropraxis(
        counts = test_count_table()[c(1, 4), , drop = FALSE],
        sample_data = test_sample_data()[c(1, 4), , drop = FALSE]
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
          select_samples(x, c(TRUE, FALSE)),
          class = "micropraxis_argument_error"
        )

        expect_error(
          # Can't "select" with a function
          select_samples(x, function(anything) TRUE),
          class = "micropraxis_argument_error"
        )
      })

      it("fails if user passes a mixture of integer indices and IDs", {
        x <- test_micropraxis_object()

        expect_error(
          select_samples(x, c(1, "Sample_3")),
          class = "micropraxis_argument_error"
        )
      })

      describe("selecting samples that don't exist", {
        x <- test_micropraxis_object()

        it("fails if you try to select a only a sample that doesn't exist (by name)", {
          expect_error(
            select_samples(x, "Sample_Whatever"),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if you try to select a only a sample that doesn't exist (by index)", {
          expect_error(
            select_samples(x, 57),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if you try to select a good sample with a bad one (by name)", {
          expect_error(
            select_samples(x, c("Sample_1", "Sample_Whatever")),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if you try to select a good sample with a bad one (by index)", {
          expect_error(
            select_samples(x, c(1, 57)),
            class = "micropraxis_argument_error"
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
          class = "micropraxis_argument_error"
        )
      })

      it("fails if there are NAs in the list of samples to keep", {
        x <- test_micropraxis_object()

        expect_error(
          select_samples(x, c("Sample_1", NA, "Sample_3")),
          class = "micropraxis_argument_error"
        )
      })

      it("names 'keep' when given a logical vector", {
        expect_error(
          select_samples(test_micropraxis_object(), c(TRUE, FALSE)),
          regexp = "'keep' must be a character or numeric vector",
          class = "micropraxis_argument_error"
        )
      })

      # R would read a negative index as "everything except"; select_samples
      # only ever lists what to retain.
      it("fails with negative indices", {
        expect_error(
          select_samples(test_micropraxis_object(), -2),
          regexp = "negative indices: -2",
          class = "micropraxis_argument_error"
        )
      })

      it("fails with a mixture of positive and negative indices", {
        expect_error(
          select_samples(test_micropraxis_object(), c(1, -2)),
          regexp = "negative indices: -2",
          class = "micropraxis_argument_error"
        )
      })

      it("fails with an index of zero", {
        expect_error(
          select_samples(test_micropraxis_object(), c(0, 1)),
          regexp = "whole numbers of at least 1: 0",
          class = "micropraxis_argument_error"
        )
      })

      it("fails with a fractional index", {
        expect_error(
          select_samples(test_micropraxis_object(), c(1, 2.7)),
          regexp = "whole numbers of at least 1: 2.7",
          class = "micropraxis_argument_error"
        )
      })

      it("fails if user passes in the same sample ID more than once", {
        expect_error(
          select_samples(
            test_micropraxis_object(),
            c("Sample_1", "Sample_1", "Sample_3")
          ),
          regexp = "duplicate values: Sample_1",
          class = "micropraxis_argument_error"
        )
      })

      it("fails if user passes in the same sample index more than once", {
        expect_error(
          select_samples(test_micropraxis_object(), c(1, 1, 3)),
          regexp = "duplicate values: 1",
          class = "micropraxis_argument_error"
        )
      })
    })

    describe("things that cause it to warn users about stuff", {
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
    })

    describe("provenance", {
      it("extends the provenance chain", {
        nsamples <- 5
        nfeatures <- 2
        x <- micropraxis(
          counts = matrix(
            # fmt: skip
            c(
              0, 0, 1, 1, 1, # feature 1
              1, 1, 1, 1, 1 # feature 2
            ),
            nrow = nsamples,
            ncol = nfeatures,
            dimnames = list(
              Samples = paste0("Sample_", seq_len(nsamples)),
              Features = paste0("Feature_", seq_len(nfeatures))
            )
          )
        )

        result <- select_samples(
          x,
          keep = c("Sample_1", "Sample_3", "Sample_4")
        )
        expect_length(provenance(result), 2)
        expect_provenance_step(
          result,
          step = "select_samples",
          arguments = list(
            keep = c("Sample_1", "Sample_3", "Sample_4"),
            drop_empty_features = TRUE
          )
        )

        result <- select_samples(result, keep = 2:3)
        expect_length(provenance(result), 3)
        expect_provenance_step(
          result,
          step = "select_samples",
          arguments = list(keep = 2:3, drop_empty_features = TRUE)
        )

        result <- select_samples(result, keep = "Sample_3")
        expect_length(provenance(result), 4)
        expect_provenance_step(
          result,
          step = "select_samples",
          arguments = list(keep = "Sample_3", drop_empty_features = TRUE)
        )
      })
    })

    describe("state", {
      it("keeps the state of the input", {
        x <- test_micropraxis_object() |>
          group_features_by_taxonomy(level = "Phylum")

        result <- select_samples(x, keep = c("Sample_1", "Sample_2"))

        expect_identical(
          object = attr(result, "micropraxis_state", exact = TRUE),
          expected = attr(x, "micropraxis_state", exact = TRUE)
        )
      })
    })
  })

  describe("drop_empty_features", {
    describe("drop_empty_features is FALSE", {
      it("throws if removing any sample leaves any features with zero observations", {
        x <- micropraxis(
          counts = matrix(
            # fmt: skip
            c(
              0, 0, 1, 1, # feature 1
              1, 1, 1, 1, # feature 2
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
          select_samples(x, 1:2, drop_empty_features = FALSE),
          class = "micropraxis_argument_error"
        )
      })
    })

    describe("drop_empty_features is TRUE", {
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
          select_samples(3:5, drop_empty_features = TRUE)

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

      it("gives the same result as removing the first two features for this example", {
        expect_equal_ignoring(
          object = select_samples(
            x,
            3:5,
            drop_empty_features = TRUE
          ),
          expected = select_features(
            x,
            3:4,
            drop_empty_samples = TRUE
          ),
          attributes = "micropraxis_provenance"
        )
      })
    })

    it("rejects a drop_empty_features that is not a single TRUE or FALSE", {
      expect_error(
        object = select_samples(
          test_micropraxis_object(),
          keep = 1:2,
          drop_empty_features = NA
        ),
        regexp = "drop_empty_features",
        class = "micropraxis_argument_error"
      )
    })
  })

  describe("data type", {
    it("rejects CLR data", {
      expect_error(
        object = select_samples(test_dataset_clr(), keep = 1),
        class = "micropraxis_state_error"
      )
    })
  })
})

# select_samples() runs the same helper as filter_samples(), but its errors
# name the function the user called.
describe("errors from the shared filtering helper", {
  it("name select_samples() as the call", {
    x <- micropraxis(counts = test_counts())

    # asv_1 has no counts in sample_2, so keeping only sample_2 empties it.
    error <- expect_error(
      select_samples(x, keep = "sample_2", drop_empty_features = FALSE),
      regexp = "Some features have zero counts after filtering",
      class = "micropraxis_argument_error"
    )

    expect_identical(
      object = error$call[[1]],
      expected = quote(select_samples)
    )
  })
})
