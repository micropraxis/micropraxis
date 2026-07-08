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
    nfeatures <- 5
    matrix(
      # fmt: skip
      c(
            1,     2,     3,     4, # feature 1 (sum 10)
           10,    20,    30,    40, # feature 2 (sum 100)
          100,   200,   300,   400, # feature 3 (sum 1000)
         1000,  2000,  3000,  4000, # feature 4 (sum 10000)
        10000, 20000, 30000, 40000  # feature 5 (sum 100000)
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

  describe("filtering features", {
    it("fails if where isn't a logical vector", {
      x <- micropraxis(
        counts = test_count_table(),
        sample_data = test_sample_data()
      )

      expect_error(
        filter_features(x, where = matrix(TRUE, nrow = 4, ncol = 5)),
        class = "micropraxis_assertion_error"
      )
    })

    it("doesn't change the original object", {
      x <- micropraxis(
        counts = test_count_table(),
        sample_data = test_sample_data()
      )

      y <- filter_features(x, where = c(TRUE, TRUE, FALSE, FALSE, FALSE))

      expect_equal(
        x,
        micropraxis(
          counts = test_count_table(),
          sample_data = test_sample_data()
        )
      )
    })

    describe("with logical vectors", {
      it("works with explicitly provided logical vector", {
        x <- micropraxis(
          counts = test_count_table(),
          sample_data = test_sample_data()
        )

        expected <- micropraxis(
          counts = test_count_table()[, 1:2],
          sample_data = test_sample_data()
        )

        actual <- x |>
          filter_features(where = c(TRUE, TRUE, FALSE, FALSE, FALSE))

        expect_equal(actual, expected)
      })

      it("handles 'fancy' filtering...it's just a logical after all", {
        x <- micropraxis(
          counts = test_count_table(),
          sample_data = test_sample_data()
        )

        expected <- micropraxis(
          counts = test_count_table()[, 3:5],
          sample_data = test_sample_data()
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
    })

    describe("filtering with functions", {
      it("handles 'fancy' filtering...it's just a logical after all", {
        x <- micropraxis(
          counts = test_count_table(),
          sample_data = test_sample_data()
        )

        expected <- micropraxis(
          counts = test_count_table()[, 3:5],
          sample_data = test_sample_data()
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
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expected <- micropraxis(
            counts = test_count_table()[, 5, drop = FALSE],
            sample_data = test_sample_data()
          )

          actual <- filter_features(
            x,
            where = c(FALSE, FALSE, FALSE, FALSE, TRUE)
          )

          expect_equal(actual, expected)
        })

        it("treats NA the same as false", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expected <- filter_features(
            x,
            where = c(FALSE, TRUE, FALSE, FALSE, TRUE)
          )

          actual <- filter_features(
            x,
            where = c(NA, TRUE, FALSE, NA, TRUE)
          )

          expect_equal(actual, expected)
        })
      })

      describe("failures", {
        it("fails if the logical vector is not the same length as num features", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expect_error(
            x |> filter_features(where = c(TRUE, TRUE, FALSE, FALSE)),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the vector isn't logical", {
          # E.g., user tries to filter by ID or something
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expect_error(
            x |> filter_features(where = letters[1:5]),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the user tries to remove all features", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expect_error(
            x |> filter_features(where = rep(FALSE, ncol(test_count_table()))),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the predicate produces more than one logical value", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expect_error(
            filter_features(x, where = function(feature) feature > 50),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the predicate produces a non-logical value", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expect_error(
            filter_features(x, where = function(feature) 50),
            class = "micropraxis_assertion_error"
          )
        })
      })

      describe("warnings", {
        it("warns if the user tries to remove no features", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expect_warning(
            x |> filter_features(where = rep(TRUE, ncol(test_count_table()))),
            class = "micropraxis_warning"
          )
        })
      })
    })

    describe("provenance", {})

    describe("state", {})
  })

  describe("filtering samples", {
    it("fails if where isn't a logical vector", {
      x <- micropraxis(
        counts = test_count_table(),
        sample_data = test_sample_data()
      )

      expect_error(
        filter_samples(x, where = matrix(TRUE, nrow = 4, ncol = 5)),
        class = "micropraxis_assertion_error"
      )
    })

    it("doesn't change the original object", {
      x <- micropraxis(
        counts = test_count_table(),
        sample_data = test_sample_data()
      )

      y <- filter_samples(x, where = c(TRUE, TRUE, FALSE, FALSE))

      expect_equal(
        x,
        micropraxis(
          counts = test_count_table(),
          sample_data = test_sample_data()
        )
      )
    })

    describe("with logical vectors", {
      it("works with explicitly provided logical vector", {
        x <- micropraxis(
          counts = test_count_table(),
          sample_data = test_sample_data()
        )

        expected <- micropraxis(
          counts = test_count_table()[1:2, , drop = FALSE],
          sample_data = test_sample_data()[1:2, , drop = FALSE]
        )

        actual <- x |>
          filter_samples(where = c(TRUE, TRUE, FALSE, FALSE))

        expect_equal(actual, expected)
      })

      it("handles 'fancy' filtering...it's just a logical after all", {
        x <- micropraxis(
          counts = test_count_table(),
          sample_data = test_sample_data()
        )

        expected <- micropraxis(
          counts = test_count_table()[2:4, , drop = FALSE],
          sample_data = test_sample_data()[2:4, , drop = FALSE]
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
    })

    describe("filtering with functions", {
      it("handles 'fancy' filtering...it's just a logical after all", {
        x <- micropraxis(
          counts = test_count_table(),
          sample_data = test_sample_data()
        )

        expected <- micropraxis(
          counts = test_count_table()[2:4, , drop = FALSE],
          sample_data = test_sample_data()[2:4, , drop = FALSE]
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
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expected <- micropraxis(
            counts = test_count_table()[4, , drop = FALSE],
            sample_data = test_sample_data()[4, , drop = FALSE]
          )

          actual <- filter_samples(
            x,
            where = c(FALSE, FALSE, FALSE, TRUE)
          )

          expect_equal(actual, expected)
        })

        it("treats NA the same as false", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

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
      })

      describe("failures", {
        it("fails if the logical vector is not the same length as num samples", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expect_error(
            x |> filter_samples(where = c(TRUE, TRUE, FALSE)),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the vector isn't logical", {
          # E.g., user tries to filter by ID or something
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expect_error(
            x |> filter_samples(where = letters[1:4]),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the user tries to remove all samples", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expect_error(
            x |> filter_samples(where = rep(FALSE, nrow(test_count_table()))),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the predicate produces more than one logical value", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expect_error(
            filter_samples(x, where = function(sample) sample > 50),
            class = "micropraxis_assertion_error"
          )
        })

        it("fails if the predicate produces a non-logical value", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expect_error(
            filter_samples(x, where = function(sample) 50),
            class = "micropraxis_assertion_error"
          )
        })
      })

      describe("warnings", {
        it("warns if the user tries to remove no samples", {
          x <- micropraxis(
            counts = test_count_table(),
            sample_data = test_sample_data()
          )

          expect_warning(
            x |> filter_samples(where = rep(TRUE, nrow(test_count_table()))),
            class = "micropraxis_warning"
          )
        })
      })
    })

    describe("provenance", {})

    describe("state", {})
  })
})
