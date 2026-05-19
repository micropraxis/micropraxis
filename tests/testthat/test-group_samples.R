# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# NOTE: many of these tests come from the featuretable package.

test_that("column_specification", {
  # These tests are a little fiddly because we have to manually quote args. It's
  # an internal function only called from group_samples, and _that_ function
  # does the substitute call, so we mimic it here with manual quoting.

  test_that("column can be a string", {
    df <- data.frame(a = 1:3, b = 4:6, c = 7:9)
    expect_equal(column_specification(df, "a"), "a")
    expect_equal(column_specification(df, "b"), "b")
  })

  test_that("column cannot be a symbol", {
    df <- data.frame(a = 1:3, b = 4:6, c = 7:9)
    expect_error(
      column_specification(df, quote(a)),
      class = "micropraxis_assertion_error"
    )
    expect_error(
      column_specification(df, quote(b)),
      class = "micropraxis_assertion_error"
    )
  })

  test_that("column must refer to something actually in the df", {
    df <- data.frame(a = 1:3, b = 4:6, c = 7:9)
    expect_error(
      column_specification(df, "d"),
      class = "micropraxis_assertion_error"
    )
  })

  test_that("symbols refer to a variable holding a column name, NOT some tidy eval thing", {
    df <- data.frame(a = 1:3, b = 4:6, c = 7:9)

    column_a <- "a"
    column_b <- "b"

    expect_equal(column_specification(df, column_a), "a")
    expect_equal(column_specification(df, column_b), "b")
  })

  # TODO: for now....
  test_that("column cannot be a vector", {
    df <- data.frame(a = 1:3, b = 4:6, c = 7:9)

    expect_error(
      column_specification(df, c("a", "b")),
      class = "micropraxis_assertion_error"
    )
  })

  test_that("column cannot be a list", {
    df <- data.frame(a = 1:3, b = 4:6, c = 7:9)

    expect_error(
      column_specification(df, list("a", "b")),
      class = "micropraxis_assertion_error"
    )
  })
})

test_that("group_samples", {
  example_data <- function() {
    count_data <- matrix(
      # fmt: skip
      c(
        # Sample 1
        0, 0, 0, 1, 10,
        # Sample 2
        0, 0, 1, 2, 20,
        # Sample 3
        0, 1, 2, 3, 30,
        # Sample 4
        1, 2, 3, 4, 40
      ),
      byrow = TRUE,
      nrow = 4,
      ncol = 5,
      dimnames = list(
        Samples = paste0("Sample_", 1:4),
        Features = paste0("Feature_", 1:5)
      )
    )

    sample_data <- data.frame(
      Location = c("Spain", "Spain", "Portugal", "Spain"),
      Season = c("Summer", "Summer", "Winter", "Winter"),
      Silliness = c("Silly", "Silly", "Silly", "Silly"),
      row.names = paste0("Sample_", 1:4),
      stringsAsFactors = FALSE
    )

    micropraxis(counts = count_data, sample_data = sample_data)
  }

  test_that("bad arguments", {
    test_that("group samples raises if 'by' isn't valid", {
      mpd <- example_data()

      expect_error(
        group_samples(mpd, by = "COLORS"),
        class = "micropraxis_assertion_error"
      )

      expect_error(
        group_samples(mpd, by = NA),
        class = "micropraxis_assertion_error"
      )

      expect_error(
        group_samples(mpd, by = NULL),
        class = "micropraxis_assertion_error"
      )
    })

    test_that("group samples raises when passed weird args", {
      mpd <- example_data()

      expect_error(group_samples(mpd, apple = 3, pie = "yum"))
    })
  })

  test_that("group samples works even if one category has only a single entry", {
    mpd <- example_data()

    expected <- micropraxis(
      counts = matrix(
        # fmt: skip
        c(
          # Spain
          1, 2, 4, 7, 70,
          # Portugal
          0, 1, 2, 3, 30
        ),
        byrow = TRUE,
        nrow = 2,
        ncol = 5,
        dimnames = list(
          # The orderering here is based on the ordering in the input data
          c("Spain", "Portugal"),
          feature_ids(mpd)
        )
      ),
      sample_data = data.frame(
        Location = c("Spain", "Portugal"),
        row.names = c("Spain", "Portugal"),
        stringsAsFactors = FALSE
      )
    )
    expected$state$grouped_by <- "Location"
    expected$provenance <- expected$provenance |>
      append_step(
        step = "group_samples",
        args = list(by = "Location")
      )

    result <- group_samples(mpd, by = "Location")
    expect_equal(result, expected, ignore_attr = FALSE)
  })

  test_that("group samples works even if a sample data col is the same for all features", {
    mpd <- example_data()

    expected <- micropraxis(
      counts = matrix(
        c(1, 3, 6, 10, 100),
        byrow = TRUE,
        nrow = 1,
        ncol = 5,
        dimnames = list("Silly", feature_ids(mpd))
      ),
      sample_data = data.frame(
        Silliness = "Silly",
        row.names = "Silly",
        stringsAsFactors = FALSE
      )
    )
    expected$state$grouped_by <- "Silliness"
    expected$provenance <- expected$provenance |>
      append_step(
        step = "group_samples",
        args = list(by = "Silliness")
      )

    expect_equal(group_samples(mpd, "Silliness"), expected)
  })

  test_that("group samples respects factor orderings of grouping variable", {
    test_that("with no NA values, and all levels present", {
      mpd <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Sample 1 (Spain)
            0, 0, 0, 1, 10,
            # Sample 2 (Spain)
            0, 0, 1, 2, 20,
            # Sample 3 (Portugal)
            0, 1, 2, 3, 30,
            # Sample 4 (Azores)
            1, 2, 3, 4, 40
          ),
          byrow = TRUE,
          nrow = 4,
          ncol = 5,
          dimnames = list(
            Samples = paste0("Sample_", 1:4),
            Features = paste0("Feature_", 1:5)
          )
        ),
        sample_data = data.frame(
          Location = factor(
            c("Spain", "Spain", "Portugal", "Azores"),
            # This is neither in alphbetical order, or in order of appearance,
            # so it should catch weird factor ordering bugs.
            levels = c("Portugal", "Azores", "Spain")
          ),
          Season = c("Summer", "Summer", "Winter", "Winter"),
          Silliness = c("Silly", "Silly", "Silly", "Silly"),
          row.names = paste0("Sample_", 1:4),
          stringsAsFactors = FALSE
        )
      )

      expected <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Portugal
            0, 1, 2, 3, 30,
            # Azores
            1, 2, 3, 4, 40,
            # Spain
            0, 0, 1, 3, 30
          ),
          byrow = TRUE,
          nrow = 3,
          ncol = 5,
          dimnames = list(
            c("Portugal", "Azores", "Spain"),
            feature_ids(mpd)
          )
        ),
        sample_data = data.frame(
          Location = factor(
            c("Portugal", "Azores", "Spain"),
            levels = c("Portugal", "Azores", "Spain")
          ),
          row.names = c("Portugal", "Azores", "Spain"),
          stringsAsFactors = FALSE
        )
      )
      expected$state$grouped_by <- "Location"
      expected$provenance <- expected$provenance |>
        append_step(
          step = "group_samples",
          args = list(by = "Location")
        )

      result <- group_samples(mpd, "Location")
      expect_equal(result, expected)
    })

    test_that("with no NA values, but one of the levels is missing", {
      mpd <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Sample 1 (Spain)
            0, 0, 0, 1, 10,
            # Sample 2 (Spain)
            0, 0, 1, 2, 20,
            # Sample 3 (Spain)
            0, 1, 2, 3, 30,
            # Sample 4 (Azores)
            1, 2, 3, 4, 40
          ),
          byrow = TRUE,
          nrow = 4,
          ncol = 5,
          dimnames = list(
            Samples = paste0("Sample_", 1:4),
            Features = paste0("Feature_", 1:5)
          )
        ),
        sample_data = data.frame(
          Location = factor(
            c("Spain", "Spain", "Spain", "Azores"),
            # This is neither in alphbetical order, or in order of appearance,
            # so it should catch weird factor ordering bugs.
            levels = c("Portugal", "Azores", "Spain")
          ),
          Season = c("Summer", "Summer", "Winter", "Winter"),
          Silliness = c("Silly", "Silly", "Silly", "Silly"),
          row.names = paste0("Sample_", 1:4),
          stringsAsFactors = FALSE
        )
      )

      expected <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Portugal
            0, 0, 0, 0, 0,
            # Azores
            1, 2, 3, 4, 40,
            # Spain
            0, 1, 3, 6, 60
          ),
          byrow = TRUE,
          nrow = 3,
          ncol = 5,
          dimnames = list(
            c("Portugal", "Azores", "Spain"),
            feature_ids(mpd)
          )
        ),
        sample_data = data.frame(
          Location = factor(
            c("Portugal", "Azores", "Spain"),
            levels = c("Portugal", "Azores", "Spain")
          ),
          row.names = c("Portugal", "Azores", "Spain"),
          stringsAsFactors = FALSE
        )
      )
      expected$state$grouped_by <- "Location"
      expected$provenance <- expected$provenance |>
        append_step(
          step = "group_samples",
          args = list(by = "Location")
        )

      result <- group_samples(mpd, "Location")
      expect_equal(result, expected)
    })

    test_that("with an NA in a level with some items that are NOT NA", {
      mpd <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Sample 1 (Spain)
            0, 0, 0, 1, 10,
            # Sample 2 (NA)
            0, 0, 1, 2, 20,
            # Sample 3 (Portugal)
            0, 1, 2, 3, 30,
            # Sample 4 (Azores)
            1, 2, 3, 4, 40
          ),
          byrow = TRUE,
          nrow = 4,
          ncol = 5,
          dimnames = list(
            Samples = paste0("Sample_", 1:4),
            Features = paste0("Feature_", 1:5)
          )
        ),
        sample_data = data.frame(
          Location = factor(
            c("Spain", NA, "Portugal", "Azores"),
            # This is neither in alphbetical order, or in order of appearance,
            # so it should catch weird factor ordering bugs.
            levels = c("Portugal", "Azores", "Spain")
          ),
          Season = c("Summer", "Summer", "Winter", "Winter"),
          Silliness = c("Silly", "Silly", "Silly", "Silly"),
          row.names = paste0("Sample_", 1:4),
          stringsAsFactors = FALSE
        )
      )

      expected <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Portugal
            0, 1, 2, 3, 30,
            # Azores
            1, 2, 3, 4, 40,
            # Spain
            0, 0, 0, 1, 10
          ),
          byrow = TRUE,
          nrow = 3,
          ncol = 5,
          dimnames = list(
            c("Portugal", "Azores", "Spain"),
            feature_ids(mpd)
          )
        ),
        sample_data = data.frame(
          Location = factor(
            c("Portugal", "Azores", "Spain"),
            levels = c("Portugal", "Azores", "Spain")
          ),
          row.names = c("Portugal", "Azores", "Spain"),
          stringsAsFactors = FALSE
        )
      )
      expected$state$grouped_by <- "Location"
      expected$provenance <- expected$provenance |>
        append_step(
          step = "group_samples",
          args = list(by = "Location")
        )

      result <- group_samples(mpd, "Location")
      expect_equal(result, expected)
    })

    test_that("with an NA in a level with a single value and that value is NA", {
      mpd <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Sample 1 (Spain)
            0, 0, 0, 1, 10,
            # Sample 2 (Spain)
            0, 0, 1, 2, 20,
            # Sample 3 (NA)
            0, 1, 2, 3, 30,
            # Sample 4 (Azores)
            1, 2, 3, 4, 40
          ),
          byrow = TRUE,
          nrow = 4,
          ncol = 5,
          dimnames = list(
            Samples = paste0("Sample_", 1:4),
            Features = paste0("Feature_", 1:5)
          )
        ),
        sample_data = data.frame(
          Location = factor(
            c("Spain", "Spain", NA, "Azores"),
            # This is neither in alphbetical order, or in order of appearance,
            # so it should catch weird factor ordering bugs.
            levels = c("Portugal", "Azores", "Spain")
          ),
          Season = c("Summer", "Summer", "Winter", "Winter"),
          Silliness = c("Silly", "Silly", "Silly", "Silly"),
          row.names = paste0("Sample_", 1:4),
          stringsAsFactors = FALSE
        )
      )

      expected <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # TODO: Portugal -- this is probably going to be odd to a user
            # because that Portugal level has no counts. This likely comes from
            # when a user explicitly sets factor levels, but doesn't really
            # realize that all samples with that factor level have dropped out
            # for whatever reason.
            0, 0, 0, 0, 0,
            # Azores
            1, 2, 3, 4, 40,
            # Spain
            0, 0, 1, 3, 30
          ),
          byrow = TRUE,
          nrow = 3,
          ncol = 5,
          dimnames = list(
            c("Portugal", "Azores", "Spain"),
            feature_ids(mpd)
          )
        ),
        sample_data = data.frame(
          Location = factor(
            c("Portugal", "Azores", "Spain"),
            levels = c("Portugal", "Azores", "Spain")
          ),
          row.names = c("Portugal", "Azores", "Spain"),
          stringsAsFactors = FALSE
        )
      )
      expected$state$grouped_by <- "Location"
      expected$provenance <- expected$provenance |>
        append_step(
          step = "group_samples",
          args = list(by = "Location")
        )

      result <- group_samples(mpd, "Location")
      expect_equal(result, expected)
    })

    test_that("with NA in a level with multiple sample, but all are NA", {
      mpd <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Sample 1 (NA)
            0, 0, 0, 1, 10,
            # Sample 2 (NA)
            0, 0, 1, 2, 20,
            # Sample 3 (Portugal)
            0, 1, 2, 3, 30,
            # Sample 4 (Azores)
            1, 2, 3, 4, 40
          ),
          byrow = TRUE,
          nrow = 4,
          ncol = 5,
          dimnames = list(
            Samples = paste0("Sample_", 1:4),
            Features = paste0("Feature_", 1:5)
          )
        ),
        sample_data = data.frame(
          Location = factor(
            c(NA, NA, "Portugal", "Azores"),
            # This is neither in alphbetical order, or in order of appearance,
            # so it should catch weird factor ordering bugs.
            levels = c("Portugal", "Azores", "Spain")
          ),
          Season = c("Summer", "Summer", "Winter", "Winter"),
          Silliness = c("Silly", "Silly", "Silly", "Silly"),
          row.names = paste0("Sample_", 1:4),
          stringsAsFactors = FALSE
        )
      )

      expected <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Portugal
            0, 1, 2, 3, 30,
            # Azores
            1, 2, 3, 4, 40,
            # Spain
            0, 0, 0, 0, 0
          ),
          byrow = TRUE,
          nrow = 3,
          ncol = 5,
          dimnames = list(
            c("Portugal", "Azores", "Spain"),
            feature_ids(mpd)
          )
        ),
        sample_data = data.frame(
          Location = factor(
            c("Portugal", "Azores", "Spain"),
            levels = c("Portugal", "Azores", "Spain")
          ),
          row.names = c("Portugal", "Azores", "Spain"),
          stringsAsFactors = FALSE
        )
      )
      expected$state$grouped_by <- "Location"
      expected$provenance <- expected$provenance |>
        append_step(
          step = "group_samples",
          args = list(by = "Location")
        )

      result <- group_samples(mpd, "Location")
      expect_equal(result, expected)
    })
  })

  test_that("handling NAs in the sample data", {
    test_that("group samples drops samples with NA in the category", {
      mpd <- example_data()

      mpd$sample_data[c(2, 4), "Location"] <- NA

      # TODO: see how feature 1 is all zeros now? Should it drop automatically
      # or should a user have to run a function to drop?
      expected <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Spain
            0, 0, 0, 1, 10,
            # Portugal
            0, 1, 2, 3, 30
          ),
          byrow = TRUE,
          nrow = 2,
          ncol = 5,
          dimnames = list(
            c("Spain", "Portugal"),
            feature_ids(mpd)
          )
        ),
        sample_data = data.frame(
          Location = c("Spain", "Portugal"),
          row.names = c("Spain", "Portugal"),
          stringsAsFactors = FALSE
        )
      )
      expected$state$grouped_by <- "Location"
      expected$provenance <- expected$provenance |>
        append_step(
          step = "group_samples",
          args = list(by = "Location")
        )

      result <- group_samples(mpd, "Location")
      expect_equal(result, expected)
    })
  })

  test_that("state guards", {
    test_that("group_samples throws state_error when data is CLR-transformed", {
      x <- example_data() |>
        replace_zeros_pseudocount(value = 0.5) |>
        clr(base = 2)

      expect_error(
        group_samples(x, "Location"),
        class = "micropraxis_state_error"
      )
    })

    test_that("you're not allowed to group data that's already been grouped", {
      x <- example_data() |> group_samples("Location")

      expect_error(
        group_samples(x, "Location"),
        class = "micropraxis_state_error"
      )
    })
  })

  test_that("provenance tracking works", {
    x <- example_data() |>
      replace_zeros_pseudocount(value = 0.5) |>
      group_samples("Location")

    expect_length(x$provenance, 2)

    expect_provenance_step(
      x,
      step = "group_samples",
      args = list(by = "Location")
    )
  })
})
