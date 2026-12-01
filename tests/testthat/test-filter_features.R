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

  describe("filtering features", {
    it("updates feature IDs, doesn't touch sample and tax IDs", {
      x <- test_micropraxis_object()

      result <- filter_features(
        x,
        where = c(FALSE, TRUE, TRUE, FALSE, FALSE, TRUE)
      )

      expect_identical(
        object = feature_ids(result),
        expected = c("Feature_2", "Feature_3", "Feature_6")
      )
      expect_identical(
        object = sample_ids(result),
        expected = paste0("Sample_", 1:4)
      )
      expect_identical(
        object = rownames(result$taxonomy),
        expected = c("Feature_2", "Feature_3", "Feature_6")
      )
      expect_identical(
        object = colnames(result$taxonomy),
        expected = c("Phylum", "Genus", "Species")
      )
    })

    it("fails if where isn't a logical vector", {
      x <- test_micropraxis_object()

      expect_error(
        filter_features(x, where = matrix(TRUE, nrow = 4, ncol = 5)),
        class = "micropraxis_argument_error"
      )
    })

    it("doesn't change the original object", {
      x <- test_micropraxis_object()

      y <- filter_features(x, where = c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE))

      expect_equal(x, test_micropraxis_object())
    })

    describe("with logical vectors", {
      it("works with explicitly provided logical vector", {
        x <- test_micropraxis_object()

        actual <- x |>
          filter_features(where = c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE))

        expected <- micropraxis(
          counts = test_count_table()[, c(1, 2, 6)],
          sample_data = test_sample_data(),
          taxonomy = test_taxonomy()[c(1, 2, 6), ]
        )

        expect_equal_ignoring(
          actual,
          expected,
          attributes = "micropraxis_provenance"
        )
      })

      it("handles 'fancy' filtering...it's just a logical after all", {
        x <- test_micropraxis_object()

        # Features whose total count in Spain samples is greater than 50
        actual <- filter_features(
          x,
          where = x$counts |>
            apply(2, function(feature) {
              sample_is_spain <- x$sample_data$Location %in% "Spain"

              sum(feature[sample_is_spain]) > 50
            })
        )

        expected <- micropraxis(
          counts = test_count_table()[, 3:6],
          sample_data = test_sample_data(),
          taxonomy = test_taxonomy()[3:6, ]
        )

        expect_equal_ignoring(
          actual,
          expected,
          attributes = "micropraxis_provenance"
        )
      })

      describe("filtering by taxonomy", {
        describe("no bubbles in the taxonomy", {
          it("filters by phylum", {
            x <- test_micropraxis_object()

            expect_equal_ignoring(
              object = filter_features(
                x,
                where = x$taxonomy[, "Phylum"] == "Phylum_1"
              ),
              expected = micropraxis(
                counts = test_count_table()[, 1:3],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[1:3, ]
              ),
              attributes = "micropraxis_provenance"
            )

            expect_equal_ignoring(
              object = filter_features(
                x,
                where = x$taxonomy[, "Phylum"] == "Phylum_2"
              ),
              expected = micropraxis(
                counts = test_count_table()[, 4:5],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[4:5, ]
              ),
              attributes = "micropraxis_provenance"
            )
          })

          it("filters by genus", {
            x <- test_micropraxis_object()

            expect_equal_ignoring(
              object = filter_features(
                x,
                where = x$taxonomy[, "Genus"] == "Genus_1"
              ),
              expected = micropraxis(
                counts = test_count_table()[, 1:2],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[1:2, ]
              ),
              attributes = "micropraxis_provenance"
            )

            expect_equal_ignoring(
              object = filter_features(
                x,
                where = x$taxonomy[, "Genus"] %in%
                  c("Genus_3", "Genus_4")
              ),
              expected = micropraxis(
                counts = test_count_table()[, 4:5],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[4:5, ]
              ),
              attributes = "micropraxis_provenance"
            )
          })

          it("filters by species", {
            x <- test_micropraxis_object()

            expect_equal_ignoring(
              object = filter_features(
                x,
                where = x$taxonomy[, "Species"] %in%
                  c("Species_1", "Species_2")
              ),
              expected = micropraxis(
                counts = test_count_table()[, 1:2],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[1:2, ]
              ),
              attributes = "micropraxis_provenance"
            )

            expect_equal_ignoring(
              object = filter_features(
                x,
                where = x$taxonomy[, "Species"] %in%
                  c("Species_3", "Species_4")
              ),
              expected = micropraxis(
                counts = test_count_table()[, 3:4],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[3:4, ]
              ),
              attributes = "micropraxis_provenance"
            )
          })
        })

        describe("bubbles in the taxonomy", {
          # We would like to be able to handle bubbles sometimes, but it
          # is tricky, because if a user says Genus_1, do they mean the one
          # associated with Phylum_1 or Phylum_2? Since we don't have a way to
          # know that, we don't have a dedicated function for it.
          it("completely ignores bubbles when creating where vector from a single taxonomy column", {
            # This one is a bit tricky. You can have cases like this:
            #
            #   Phylum_1 -> Genus_1 -> Species_1
            #   Phylum_1 -> Genus_1 -> Species_2
            #   Phylum_2 -> Genus_1 -> Species_3
            #
            # You see how the rank name Genus_1 is duplicated? Only the first two
            # are actually the same genus though. They two actual ones are in two
            # different phyla but they share the same name.
            #
            # This is what I call "bubbles" in the taxonomy. If you just treat a
            # single taxonomy column as an atomic unit, then you will get errors
            # due to these bubbles. So special care must be taken to handle them
            # properly.

            counts <- matrix(
              # fmt: skip
              c(
                # Feature 1
                1, 10, 100,
                # Feature 2
                2, 20, 200,
                # Feature 3
                3, 30, 300,
                # Feature 4
                4, 40, 400
              ),
              byrow = FALSE,
              nrow = 3,
              ncol = 4,
              dimnames = list(
                paste0("Sample_", 1:3),
                paste0("Feature_", 1:4)
              )
            )

            taxonomy <- data.frame(
              Phylum = c("Phylum_1", "Phylum_1", "Phylum_2", "Phylum_1"),
              Genus = c("Genus_1", "Genus_1", "Genus_1", "Genus_2"),
              Species = c("Species_1", "Species_2", "Species_3", "Species_4"),
              row.names = paste0("Feature_", 1:4)
            )

            x <- micropraxis(counts = counts, taxonomy = taxonomy)

            actual <- filter_features(
              x,
              where = x$taxonomy[, "Genus"] == "Genus_1"
            )

            expected <- micropraxis(
              counts = counts[, 1:3],
              taxonomy = taxonomy[1:3, ]
            )

            expect_equal_ignoring(
              actual,
              expected,
              attributes = "micropraxis_provenance"
            )
          })
        })
      })
    })

    describe("filtering with functions", {
      it("handles 'fancy' filtering...it's just a logical after all", {
        x <- test_micropraxis_object()

        actual <- filter_features(x, where = function(feature) {
          abundance_in_spain <- feature[x$sample_data$Location %in% "Spain"]
          sum(abundance_in_spain) > 50
        })

        expected <- micropraxis(
          counts = test_count_table()[, 3:6],
          sample_data = test_sample_data(),
          taxonomy = test_taxonomy()[3:6, ]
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
        it("works if no taxonomy info is present", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          actual <- filter_features(
            x,
            where = c(TRUE, FALSE, TRUE, TRUE, FALSE, TRUE)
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

          actual <- filter_features(
            x,
            where = c(TRUE, FALSE, TRUE, TRUE, FALSE, TRUE)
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
      })

      describe("failures", {
        it("fails if the logical vector is not the same length as num features", {
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_features(where = c(TRUE, TRUE, FALSE, FALSE)),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if the vector isn't logical", {
          # E.g., user tries to filter by ID or something
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_features(where = letters[1:5]),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if the logical vector contains NA", {
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_features(where = c(NA, TRUE, FALSE, NA, TRUE, NA)),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if the user tries to remove all features", {
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_features(where = rep(FALSE, ncol(test_count_table()))),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if only one feature would remain", {
          x <- test_micropraxis_object()

          expect_error(
            filter_features(
              x,
              where = c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE)
            ),
            regexp = "at least two features are required",
            class = "micropraxis_argument_error"
          )
        })

        it("fails if the predicate produces more than one logical value", {
          x <- test_micropraxis_object()

          expect_error(
            filter_features(x, where = function(feature) feature > 50),
            class = "micropraxis_argument_error"
          )
        })

        it("fails if the predicate produces a non-logical value", {
          x <- test_micropraxis_object()

          expect_error(
            filter_features(x, where = function(feature) 50),
            class = "micropraxis_argument_error"
          )
        })
      })

      describe("warnings", {
        it("warns if the user tries to remove no features", {
          x <- test_micropraxis_object()

          expect_warning(
            x |> filter_features(where = rep(TRUE, ncol(test_count_table()))),
            class = "micropraxis_warning"
          )
        })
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

        result <- filter_features(
          x,
          where = c(TRUE, FALSE, TRUE, TRUE, FALSE, TRUE)
        )
        expect_length(provenance(result), 2)
        expect_provenance_step(
          result,
          step = "filter_features",
          arguments = list(
            where = c(TRUE, FALSE, TRUE, TRUE, FALSE, TRUE),
            drop_empty_samples = TRUE
          )
        )

        result <- filter_features(result, where = c(FALSE, TRUE, TRUE, TRUE))
        expect_length(provenance(result), 3)
        expect_provenance_step(
          result,
          step = "filter_features",
          arguments = list(
            where = c(FALSE, TRUE, TRUE, TRUE),
            drop_empty_samples = TRUE
          )
        )

        result <- filter_features(result, where = c(FALSE, TRUE, TRUE))
        expect_length(provenance(result), 4)
        expect_provenance_step(
          result,
          step = "filter_features",
          arguments = list(
            where = c(FALSE, TRUE, TRUE),
            drop_empty_samples = TRUE
          )
        )
      })
    })

    describe("state", {
      it("keeps the state of the input", {
        x <- test_micropraxis_object() |>
          group_features_by_taxonomy(level = "Phylum")

        result <- filter_features(x, where = c(TRUE, FALSE, TRUE))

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
          filter_features(
            x,
            where = c(TRUE, TRUE, FALSE),
            drop_empty_samples = FALSE
          ),
          class = "micropraxis_argument_error"
        )
      })

      it("reports the ids of the empty samples in the error message", {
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
          filter_features(
            x,
            where = c(TRUE, TRUE, FALSE),
            drop_empty_samples = FALSE
          ),
          regexp = "sample_ids: Sample_1"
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
          filter_features(
            c(FALSE, FALSE, TRUE, TRUE),
            drop_empty_samples = TRUE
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

      it("gives the same result as removing the first two samples for this example", {
        expect_equal_ignoring(
          object = filter_features(
            x,
            c(FALSE, FALSE, TRUE, TRUE),
            drop_empty_samples = TRUE
          ),
          expected = filter_samples(
            x,
            c(FALSE, FALSE, TRUE, TRUE, TRUE),
            drop_empty_features = TRUE
          ),
          attributes = "micropraxis_provenance"
        )
      })
    })

    it("rejects a drop_empty_samples that is not a single TRUE or FALSE", {
      expect_error(
        object = filter_features(
          test_micropraxis_object(),
          where = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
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
        object = filter_features(
          test_dataset_clr(),
          where = c(TRUE, TRUE, FALSE)
        ),
        class = "micropraxis_state_error"
      )
    })
  })
})

describe("errors from the shared filtering helper", {
  it("name filter_features() as the call", {
    x <- micropraxis(counts = test_counts())

    error <- expect_error(
      filter_features(x, where = c(TRUE, FALSE)),
      regexp = "'where' must be the same length as the number of features",
      class = "micropraxis_argument_error"
    )

    expect_identical(
      object = error$call[[1]],
      expected = quote(filter_features)
    )
  })
})
