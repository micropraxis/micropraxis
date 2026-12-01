# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("filtering", {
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
    # NOTE: this one doesn't have any of the weird/tricky cases. Specific tests
    # will handle those.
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
      row.names = paste0("Feature_", 1:6)
    )
  }

  test_micropraxis_object <- function() {
    micropraxis(
      counts = test_count_table(),
      sample_data = test_sample_data(),
      taxonomy = test_taxonomy()
    )
  }

  describe("filtering samples", {
    it("updates sample IDs, doesn't touch feature and tax IDs", {
      x <- test_micropraxis_object()

      result <- filter_samples(
        x,
        where = c(FALSE, TRUE, FALSE, TRUE)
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

    it("fails if where isn't a logical vector", {
      x <- test_micropraxis_object()

      expect_error(
        filter_samples(x, where = matrix(TRUE, nrow = 4, ncol = 5)),
        class = "micropraxis_argument_error"
      )
    })

    it("doesn't change the original object", {
      x <- test_micropraxis_object()

      y <- filter_samples(x, where = c(TRUE, TRUE, FALSE, FALSE))

      expect_equal(x, test_micropraxis_object())
    })

    describe("with logical vectors", {
      it("works with explicitly provided logical vector", {
        x <- test_micropraxis_object()

        expected <- micropraxis(
          counts = test_count_table()[1:2, , drop = FALSE],
          sample_data = test_sample_data()[1:2, , drop = FALSE],
          taxonomy = test_taxonomy()
        )

        actual <- x |>
          filter_samples(where = c(TRUE, TRUE, FALSE, FALSE))

        expect_equal_ignoring(
          actual,
          expected,
          attributes = "micropraxis_provenance"
        )
      })

      it("handles 'fancy' filtering...it's just a logical after all", {
        x <- test_micropraxis_object()

        # Samples whose counts in features 3 through 5 are greater than 15000
        actual <- filter_samples(
          x,
          where = x$counts |>
            apply(1, function(sample) {
              sum(sample[3:5]) > 15000
            })
        )

        expected <- micropraxis(
          counts = test_count_table()[2:4, , drop = FALSE],
          sample_data = test_sample_data()[2:4, , drop = FALSE],
          taxonomy = test_taxonomy()
        )

        expect_equal_ignoring(
          actual,
          expected,
          attributes = "micropraxis_provenance"
        )
      })

      it("can work with sample metadata in the base R way", {
        x <- test_micropraxis_object()

        expect_equal_ignoring(
          object = filter_samples(
            x,
            where = x$sample_data$Location %in% "Spain"
          ),
          expected = micropraxis(
            counts = test_count_table()[c(1, 4), , drop = FALSE],
            sample_data = test_sample_data()[c(1, 4), , drop = FALSE],
            taxonomy = test_taxonomy()
          ),
          attributes = "micropraxis_provenance"
        )

        expect_equal_ignoring(
          object = filter_samples(
            x,
            where = x$sample_data$Season %in% "Summer"
          ),
          expected = micropraxis(
            counts = test_count_table()[1, , drop = FALSE],
            sample_data = test_sample_data()[1, , drop = FALSE],
            taxonomy = test_taxonomy()
          ),
          attributes = "micropraxis_provenance"
        )

        it("can filter out samples with NA for some variable", {
          x <- test_micropraxis_object()

          expect_equal_ignoring(
            object = filter_samples(
              x,
              where = !is.na(x$sample_data$Location)
            ),
            expected = micropraxis(
              counts = test_count_table()[c(1, 2, 4), , drop = FALSE],
              sample_data = test_sample_data()[c(1, 2, 4), , drop = FALSE],
              taxonomy = test_taxonomy()
            ),
            attributes = "micropraxis_provenance"
          )

          expect_equal_ignoring(
            object = filter_samples(
              x,
              where = !is.na(x$sample_data$Season)
            ),
            expected = micropraxis(
              counts = test_count_table()[c(1, 2, 4), , drop = FALSE],
              sample_data = test_sample_data()[c(1, 2, 4), , drop = FALSE],
              taxonomy = test_taxonomy()
            ),
            attributes = "micropraxis_provenance"
          )

          # "Fancy" metadata filtering
          sample_count_per_location <- table(x$sample_data$Location)
          locations_with_at_least_two_samples <- Filter(
            isTRUE,
            sample_count_per_location >= 2
          ) |>
            names()

          expect_equal_ignoring(
            object = filter_samples(
              x,
              where = x$sample_data$Location %in%
                locations_with_at_least_two_samples
            ),
            expected = micropraxis(
              counts = test_count_table()[c(1, 4), , drop = FALSE],
              sample_data = test_sample_data()[c(1, 4), , drop = FALSE],
              taxonomy = test_taxonomy()
            ),
            attributes = "micropraxis_provenance"
          )
        })
      })
    })

    describe("filtering with functions", {
      it("handles 'fancy' filtering...it's just a logical after all", {
        x <- test_micropraxis_object()

        actual <- filter_samples(x, where = function(sample) {
          sum(sample[3:5]) > 15000
        })

        expected <- micropraxis(
          counts = test_count_table()[2:4, , drop = FALSE],
          sample_data = test_sample_data()[2:4, , drop = FALSE],
          taxonomy = test_taxonomy()
        )

        expect_equal_ignoring(
          actual,
          expected,
          attributes = "micropraxis_provenance"
        )
      })
    })

    describe("edge cases", {
      describe("edge cases that work out okay", {
        it("handles the case where only one sample remains after filtering", {
          x <- test_micropraxis_object()

          actual <- filter_samples(
            x,
            where = c(FALSE, FALSE, FALSE, TRUE)
          )

          expected <- micropraxis(
            counts = test_count_table()[4, , drop = FALSE],
            sample_data = test_sample_data()[4, , drop = FALSE],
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

          actual <- filter_samples(x, where = c(TRUE, FALSE, FALSE, TRUE))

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

        it("works if no sample data are present", {
          x <- micropraxis(
            counts = test_count_table(),
            taxonomy = test_taxonomy()
          )

          actual <- filter_samples(x, where = c(TRUE, FALSE, FALSE, TRUE))

          expected <- micropraxis(
            counts = test_count_table()[c(1, 4), , drop = FALSE],
            taxonomy = test_taxonomy()
          )

          expect_equal_ignoring(
            actual,
            expected,
            attributes = "micropraxis_provenance"
          )
        })
      })

      describe("failures", {
        it("fails if the logical vector is not the same length as num samples", {
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_samples(where = c(TRUE, TRUE, FALSE)),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if the vector isn't logical", {
          # E.g., user tries to filter by ID or something
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_samples(where = letters[1:4]),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if the logical vector contains NA", {
          # Sample_3 has no Location, so `==` gives NA for it.
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_samples(where = x$sample_data$Location == "Spain"),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if the user tries to remove all samples", {
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_samples(where = rep(FALSE, nrow(test_count_table()))),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if the predicate produces more than one logical value", {
          x <- test_micropraxis_object()

          expect_error(
            filter_samples(x, where = function(sample) sample > 50),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if the predicate produces a non-logical value", {
          x <- test_micropraxis_object()

          expect_error(
            filter_samples(x, where = function(sample) 50),
            class = "micropraxis_argument_error"
          )
        })
      })

      describe("warnings", {
        it("warns if the user tries to remove no samples", {
          x <- test_micropraxis_object()

          expect_warning(
            filter_samples(x, where = rep(TRUE, nrow(test_count_table()))),
            class = "micropraxis_warning"
          )
        })
      })
    })

    describe("provenance", {
      nsamples <- 5
      nfeatures <- 2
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

      result <- filter_samples(
        x,
        where = c(TRUE, FALSE, TRUE, TRUE, FALSE)
      )
      expect_length(provenance(result), 2)
      expect_provenance_step(
        result,
        step = "filter_samples",
        arguments = list(
          where = c(TRUE, FALSE, TRUE, TRUE, FALSE),
          drop_empty_features = TRUE
        )
      )

      result <- filter_samples(result, where = c(FALSE, TRUE, TRUE))
      expect_length(provenance(result), 3)
      expect_provenance_step(
        result,
        step = "filter_samples",
        arguments = list(
          where = c(FALSE, TRUE, TRUE),
          drop_empty_features = TRUE
        )
      )

      result <- filter_samples(result, where = c(FALSE, TRUE))
      expect_length(provenance(result), 4)
      expect_provenance_step(
        result,
        step = "filter_samples",
        arguments = list(where = c(FALSE, TRUE), drop_empty_features = TRUE)
      )
    })

    describe("state", {
      it("keeps the state of the input", {
        x <- test_micropraxis_object() |>
          group_features_by_taxonomy(level = "Phylum")

        result <- filter_samples(x, where = c(TRUE, TRUE, FALSE, TRUE))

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
              1, 1, 1, 1  # feature 3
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
          filter_samples(
            x,
            where = c(TRUE, TRUE, FALSE, FALSE),
            drop_empty_features = FALSE
          ),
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
          filter_samples(
            c(FALSE, FALSE, TRUE, TRUE, TRUE),
            drop_empty_features = TRUE
          )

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
          object = filter_samples(
            x,
            c(FALSE, FALSE, TRUE, TRUE, TRUE),
            drop_empty_features = TRUE
          ),
          expected = filter_features(
            x,
            c(FALSE, FALSE, TRUE, TRUE),
            drop_empty_samples = TRUE
          ),
          attributes = "micropraxis_provenance"
        )
      })
    })

    it("rejects a drop_empty_features that is not a single TRUE or FALSE", {
      expect_error(
        object = filter_samples(
          test_micropraxis_object(),
          where = c(TRUE, TRUE, FALSE, FALSE),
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
        object = filter_samples(test_dataset_clr(), where = c(TRUE, FALSE)),
        class = "micropraxis_state_error"
      )
    })
  })
})
