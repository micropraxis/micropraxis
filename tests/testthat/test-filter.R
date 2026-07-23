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
    it("fails if where isn't a logical vector", {
      x <- test_micropraxis_object()

      expect_error(
        filter_features(x, where = matrix(TRUE, nrow = 4, ncol = 5)),
        class = "micropraxis_assertion_error"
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

        expected <- micropraxis(
          counts = test_count_table()[, c(1, 2, 6)],
          sample_data = test_sample_data(),
          taxonomy = test_taxonomy()[c(1, 2, 6), ]
        )

        actual <- x |>
          filter_features(where = c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE))

        expect_equal(actual, expected)
      })

      it("handles 'fancy' filtering...it's just a logical after all", {
        x <- test_micropraxis_object()

        expected <- micropraxis(
          counts = test_count_table()[, 3:6],
          sample_data = test_sample_data(),
          taxonomy = test_taxonomy()[3:6, ]
        )

        # Features whose total count in Spain samples is greater than 50
        actual <- filter_features(
          x,
          where = counts(x) |>
            apply(2, function(feature) {
              sample_is_spain <- sample_data(x)$Location %in% "Spain"

              sum(feature[sample_is_spain]) > 50
            })
        )

        expect_equal(actual, expected)
      })

      describe("filtering by taxonomy", {
        describe("no bubbles in the taxonomy", {
          it("filters by phylum", {
            x <- test_micropraxis_object()

            expect_equal(
              object = filter_features(
                x,
                where = taxonomy(x)[, "Phylum"] == "Phylum_1"
              ),
              expected = micropraxis(
                counts = test_count_table()[, 1:3],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[1:3, ]
              )
            )

            expect_equal(
              object = filter_features(
                x,
                where = taxonomy(x)[, "Phylum"] == "Phylum_2"
              ),
              expected = micropraxis(
                counts = test_count_table()[, 4:5],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[4:5, ]
              )
            )

            expect_equal(
              object = filter_features(
                x,
                where = taxonomy(x)[, "Phylum"] == "Phylum_3"
              ),
              expected = micropraxis(
                counts = test_count_table()[, 6, drop = FALSE],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[6, , drop = FALSE]
              )
            )
          })

          it("filters by genus", {
            x <- test_micropraxis_object()

            expect_equal(
              object = filter_features(
                x,
                where = taxonomy(x)[, "Genus"] == "Genus_1"
              ),
              expected = micropraxis(
                counts = test_count_table()[, 1:2],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[1:2, ]
              )
            )

            expect_equal(
              object = filter_features(
                x,
                where = taxonomy(x)[, "Genus"] == "Genus_3"
              ),
              expected = micropraxis(
                counts = test_count_table()[, 4, drop = FALSE],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[4, , drop = FALSE]
              )
            )
          })

          it("filters by species", {
            x <- test_micropraxis_object()

            expect_equal(
              object = filter_features(
                x,
                where = taxonomy(x)[, "Species"] == "Species_1"
              ),
              expected = micropraxis(
                counts = test_count_table()[, 1, drop = FALSE],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[1, , drop = FALSE]
              )
            )

            expect_equal(
              object = filter_features(
                x,
                where = taxonomy(x)[, "Species"] == "Species_3"
              ),
              expected = micropraxis(
                counts = test_count_table()[, 3, drop = FALSE],
                sample_data = test_sample_data(),
                taxonomy = test_taxonomy()[3, , drop = FALSE]
              )
            )
          })
        })

        describe("bubbles in the taxonomy", {
          # TODO: we would like to be able to handle bubbles sometimes! But it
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
              where = taxonomy(x)[, "Genus"] == "Genus_1"
            )

            expected <- micropraxis(
              counts = counts[, 1:3],
              taxonomy = taxonomy[1:3, ]
            )

            expect_equal(actual, expected)
          })
        })
      })
    })

    describe("filtering with functions", {
      it("handles 'fancy' filtering...it's just a logical after all", {
        x <- test_micropraxis_object()

        expected <- micropraxis(
          counts = test_count_table()[, 3:6],
          sample_data = test_sample_data(),
          taxonomy = test_taxonomy()[3:6, ]
        )

        actual <- filter_features(x, where = function(feature) {
          abundance_in_spain <- feature[sample_data(x)$Location %in% "Spain"]
          sum(abundance_in_spain) > 50
        })

        expect_equal(actual, expected)
      })
    })

    describe("edge cases", {
      describe("edge cases that work out okay", {
        it("handles the case where only one feature remains after filtering", {
          x <- test_micropraxis_object()

          expected <- micropraxis(
            counts = test_count_table()[, 5, drop = FALSE],
            sample_data = test_sample_data(),
            taxonomy = test_taxonomy()[5, , drop = FALSE]
          )

          actual <- filter_features(
            x,
            where = c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE)
          )

          expect_equal(actual, expected)
        })

        it("treats NA the same as false", {
          x <- test_micropraxis_object()

          expected <- filter_features(
            x,
            where = c(FALSE, TRUE, FALSE, FALSE, TRUE, FALSE)
          )

          actual <- filter_features(
            x,
            where = c(NA, TRUE, FALSE, NA, TRUE, NA)
          )

          expect_equal(actual, expected)
        })

        it("works if no taxonomy info is present", {})
        it("works if no sample data are present", {})
      })

      describe("failures", {
        it("fails if the logical vector is not the same length as num features", {
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_features(where = c(TRUE, TRUE, FALSE, FALSE)),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the vector isn't logical", {
          # E.g., user tries to filter by ID or something
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_features(where = letters[1:5]),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the user tries to remove all features", {
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_features(where = rep(FALSE, ncol(test_count_table()))),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the predicate produces more than one logical value", {
          x <- test_micropraxis_object()

          expect_error(
            filter_features(x, where = function(feature) feature > 50),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the predicate produces a non-logical value", {
          x <- test_micropraxis_object()

          expect_error(
            filter_features(x, where = function(feature) 50),
            class = "micropraxis_assertion_error"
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
            tmp$actual <- filter_features(x, where = c(TRUE, FALSE)),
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
    })

    describe("provenance", {})

    describe("state", {})
  })

  describe("filtering samples", {
    it("fails if where isn't a logical vector", {
      x <- test_micropraxis_object()

      expect_error(
        filter_samples(x, where = matrix(TRUE, nrow = 4, ncol = 5)),
        class = "micropraxis_assertion_error"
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

        expect_equal(actual, expected)
      })

      it("handles 'fancy' filtering...it's just a logical after all", {
        x <- test_micropraxis_object()

        expected <- micropraxis(
          counts = test_count_table()[2:4, , drop = FALSE],
          sample_data = test_sample_data()[2:4, , drop = FALSE],
          taxonomy = test_taxonomy()
        )

        # Samples whose counts in features 3 through 5 are greater than 15000
        actual <- filter_samples(
          x,
          where = counts(x) |>
            apply(1, function(sample) {
              sum(sample[3:5]) > 15000
            })
        )

        expect_equal(actual, expected)
      })

      it("can work with sample metadata in the base R way", {
        x <- test_micropraxis_object()

        expect_equal(
          object = filter_samples(
            x,
            where = sample_data(x)$Location %in% "Spain"
          ),
          expected = micropraxis(
            counts = test_count_table()[c(1, 4), , drop = FALSE],
            sample_data = test_sample_data()[c(1, 4), , drop = FALSE],
            taxonomy = test_taxonomy()
          )
        )

        expect_equal(
          object = filter_samples(
            x,
            where = sample_data(x)$Season %in% "Summer"
          ),
          expected = micropraxis(
            counts = test_count_table()[1, , drop = FALSE],
            sample_data = test_sample_data()[1, , drop = FALSE],
            taxonomy = test_taxonomy()
          )
        )

        it("can filter out samples with NA for some variable", {
          x <- test_micropraxis_object()

          expect_equal(
            object = filter_samples(
              x,
              where = !is.na(sample_data(x)$Location)
            ),
            expected = micropraxis(
              counts = test_count_table()[c(1, 2, 4), , drop = FALSE],
              sample_data = test_sample_data()[c(1, 2, 4), , drop = FALSE],
              taxonomy = test_taxonomy()
            )
          )

          expect_equal(
            object = filter_samples(
              x,
              where = !is.na(sample_data(x)$Season)
            ),
            expected = micropraxis(
              counts = test_count_table()[c(1, 2, 4), , drop = FALSE],
              sample_data = test_sample_data()[c(1, 2, 4), , drop = FALSE],
              taxonomy = test_taxonomy()
            )
          )

          # "Fancy" metadata filtering
          sample_count_per_location <- table(sample_data(x)$Location)
          locations_with_at_least_two_samples <- Filter(
            isTRUE,
            sample_count_per_location >= 2
          ) |>
            names()

          expect_equal(
            object = filter_samples(
              x,
              where = sample_data(x)$Location %in%
                locations_with_at_least_two_samples
            ),
            expected = micropraxis(
              counts = test_count_table()[c(1, 4), , drop = FALSE],
              sample_data = test_sample_data()[c(1, 4), , drop = FALSE],
              taxonomy = test_taxonomy()
            )
          )
        })
      })
    })

    describe("filtering with functions", {
      it("handles 'fancy' filtering...it's just a logical after all", {
        x <- test_micropraxis_object()

        expected <- micropraxis(
          counts = test_count_table()[2:4, , drop = FALSE],
          sample_data = test_sample_data()[2:4, , drop = FALSE],
          taxonomy = test_taxonomy()
        )

        actual <- filter_samples(x, where = function(sample) {
          sum(sample[3:5]) > 15000
        })

        expect_equal(actual, expected)
      })
    })

    describe("edge cases", {
      describe("edge cases that work out okay", {
        it("handles the case where only one sample remains after filtering", {
          x <- test_micropraxis_object()

          expected <- micropraxis(
            counts = test_count_table()[4, , drop = FALSE],
            sample_data = test_sample_data()[4, , drop = FALSE],
            taxonomy = test_taxonomy()
          )

          actual <- filter_samples(
            x,
            where = c(FALSE, FALSE, FALSE, TRUE)
          )

          expect_equal(actual, expected)
        })

        it("treats NA the same as false", {
          x <- test_micropraxis_object()

          expected <- filter_samples(
            x,
            where = c(FALSE, TRUE, FALSE, TRUE)
          )

          actual <- filter_samples(
            x,
            where = c(NA, TRUE, FALSE, TRUE)
          )

          expect_equal(actual, expected)
        })

        it("works if no taxonomy info is present", {})
        it("works if no sample data are present", {})
      })

      describe("failures", {
        it("fails if the logical vector is not the same length as num samples", {
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_samples(where = c(TRUE, TRUE, FALSE)),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the vector isn't logical", {
          # E.g., user tries to filter by ID or something
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_samples(where = letters[1:4]),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the user tries to remove all samples", {
          x <- test_micropraxis_object()

          expect_error(
            x |> filter_samples(where = rep(FALSE, nrow(test_count_table()))),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the predicate produces more than one logical value", {
          x <- test_micropraxis_object()

          expect_error(
            filter_samples(x, where = function(sample) sample > 50),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the predicate produces a non-logical value", {
          x <- test_micropraxis_object()

          expect_error(
            filter_samples(x, where = function(sample) 50),
            class = "micropraxis_assertion_error"
          )
        })
      })

      describe("warnings", {
        it("warns if the user tries to remove no samples", {
          x <- test_micropraxis_object()

          expect_warning(
            x |> filter_samples(where = rep(TRUE, nrow(test_count_table()))),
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
            tmp$actual <- filter_samples(
              x,
              where = c(TRUE, TRUE, FALSE, FALSE)
            ),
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
    })

    describe("provenance", {})

    describe("state", {})
  })
})
