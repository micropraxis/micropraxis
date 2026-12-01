# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

test_that("group features by taxonomy works", {
  example_data <- function() {
    count_data <- matrix(
      # fmt: skip
      c(
        # Feature 1
        1, 10, 100, 1000,
        # Feature 2
        2, 20, 200, 2000,
        # Feature 3
        3, 30, 300, 3000,
        # Feature 4
        4, 40, 400, 4000,
        # Feature 5
        5, 50, 500, 5000,
        # Feature 6
        6, 60, 600, 6000
      ),
      byrow = FALSE,
      nrow = 4,
      ncol = 6,
      dimnames = list(
        Samples = paste0("Sample_", 1:4),
        Features = paste0("Feature_", 1:6)
      )
    )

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

    sample_data <- data.frame(
      Location = c("Spain", "Spain", "Portugal", "Spain"),
      Season = c("Summer", "Summer", "Winter", "Winter"),
      row.names = paste0("Sample_", 1:4),
      stringsAsFactors = FALSE
    )

    micropraxis(
      counts = count_data,
      sample_data = sample_data,
      taxonomy = taxonomy
    )
  }

  test_that("taxonomy table as a matrix is okay", {
    from_data_frame <- example_data()
    # The dataset stores its taxonomy as a character matrix, so passing it back
    # in gives the same taxonomy in matrix form.
    from_matrix <- micropraxis(
      counts = from_data_frame$counts,
      sample_data = from_data_frame$sample_data,
      taxonomy = from_data_frame$taxonomy
    )

    expect_equal_ignoring(
      group_features_by_taxonomy(from_matrix, level = "Phylum"),
      group_features_by_taxonomy(from_data_frame, level = "Phylum"),
      attributes = "micropraxis_provenance"
    )
  })

  test_that("grouping works", {
    test_that("grouping by phylum", {
      mpd <- example_data()

      expected <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Phylum 1
            6, 60, 600, 6000,
            # Phylum 2
            9, 90, 900, 9000,
            # Phylum 3
            6, 60, 600, 6000
          ),
          byrow = FALSE,
          nrow = 4,
          ncol = 3,
          dimnames = list(
            paste0("Sample_", 1:4),
            paste0("Phylum_", 1:3)
          )
        ),
        # These two stay the same
        sample_data = mpd$sample_data,
        taxonomy = data.frame(
          Phylum = paste0("Phylum_", 1:3),
          row.names = paste0("Phylum_", 1:3)
        )
      )
      state <- attr(expected, "micropraxis_state", exact = TRUE)
      state$features_grouped_by_taxonomy_level <- "Phylum"
      attr(expected, "micropraxis_state") <- state

      result <- group_features_by_taxonomy(mpd, level = "Phylum")

      expect_equal_ignoring(
        result,
        expected,
        attributes = "micropraxis_provenance"
      )
      expect_identical(
        object = feature_ids(result),
        expected = paste0("Phylum_", 1:3)
      )
      expect_identical(
        object = sample_ids(result),
        expected = paste0("Sample_", 1:4)
      )
      expect_identical(
        object = rownames(result$taxonomy),
        expected = paste0("Phylum_", 1:3)
      )
      expect_identical(
        object = colnames(result$taxonomy),
        expected = "Phylum"
      )
    })

    test_that("grouping by genus", {
      mpd <- example_data()

      expected <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Genus 1
            3, 30, 300, 3000,
            # Genus 2
            3, 30, 300, 3000,
            # Genus 3
            4, 40, 400, 4000,
            # Genus 4
            5, 50, 500, 5000,
            # Genus 5
            6, 60, 600, 6000
          ),
          byrow = FALSE,
          nrow = 4,
          ncol = 5,
          dimnames = list(
            paste0("Sample_", 1:4),
            c(
              "Phylum_1;Genus_1",
              "Phylum_1;Genus_2",
              "Phylum_2;Genus_3",
              "Phylum_2;Genus_4",
              "Phylum_3;Genus_5"
            )
          )
        ),
        # These two stay the same
        sample_data = mpd$sample_data,
        taxonomy = data.frame(
          Phylum = c(
            "Phylum_1",
            "Phylum_1",
            "Phylum_2",
            "Phylum_2",
            "Phylum_3"
          ),
          Genus = c(
            "Genus_1",
            "Genus_2",
            "Genus_3",
            "Genus_4",
            "Genus_5"
          ),
          row.names = c(
            "Phylum_1;Genus_1",
            "Phylum_1;Genus_2",
            "Phylum_2;Genus_3",
            "Phylum_2;Genus_4",
            "Phylum_3;Genus_5"
          )
        )
      )
      state <- attr(expected, "micropraxis_state", exact = TRUE)
      state$features_grouped_by_taxonomy_level <- "Genus"
      attr(expected, "micropraxis_state") <- state
      result <- group_features_by_taxonomy(mpd, level = "Genus")

      expect_equal_ignoring(
        result,
        expected,
        attributes = "micropraxis_provenance"
      )
      expect_identical(
        object = feature_ids(result),
        expected = c(
          "Phylum_1;Genus_1",
          "Phylum_1;Genus_2",
          "Phylum_2;Genus_3",
          "Phylum_2;Genus_4",
          "Phylum_3;Genus_5"
        )
      )
      expect_identical(
        object = sample_ids(result),
        expected = paste0("Sample_", 1:4)
      )
      expect_identical(
        object = rownames(result$taxonomy),
        expected = feature_ids(result)
      )
      expect_identical(
        object = colnames(result$taxonomy),
        expected = c("Phylum", "Genus")
      )
    })

    test_that("grouping by species", {
      mpd <- example_data()

      result <- group_features_by_taxonomy(mpd, level = "Species")

      expected <- micropraxis(
        counts = matrix(
          # fmt: skip
          c(
            # Species 1
            1, 10, 100, 1000,
            # Species 2
            2, 20, 200, 2000,
            # Species 3
            3, 30, 300, 3000,
            # Species 4
            4, 40, 400, 4000,
            # Species 5
            5, 50, 500, 5000,
            # Species 6
            6, 60, 600, 6000
          ),
          byrow = FALSE,
          nrow = 4,
          ncol = 6,
          dimnames = list(
            paste0("Sample_", 1:4),
            c(
              "Phylum_1;Genus_1;Species_1",
              "Phylum_1;Genus_1;Species_2",
              "Phylum_1;Genus_2;Species_3",
              "Phylum_2;Genus_3;Species_4",
              "Phylum_2;Genus_4;Species_5",
              "Phylum_3;Genus_5;Species_6"
            )
          )
        ),
        # These two stay the same
        sample_data = mpd$sample_data,
        taxonomy = mpd$taxonomy |>
          `rownames<-`(c(
            "Phylum_1;Genus_1;Species_1",
            "Phylum_1;Genus_1;Species_2",
            "Phylum_1;Genus_2;Species_3",
            "Phylum_2;Genus_3;Species_4",
            "Phylum_2;Genus_4;Species_5",
            "Phylum_3;Genus_5;Species_6"
          ))
      )
      state <- attr(expected, "micropraxis_state", exact = TRUE)
      state$features_grouped_by_taxonomy_level <- "Species"
      attr(expected, "micropraxis_state") <- state

      expect_equal_ignoring(
        result,
        expected,
        attributes = "micropraxis_provenance"
      )
    })
  })

  test_that("repeated rank names are handled correctly", {
    # This one is a bit tricky. You can have cases like this:
    #
    #   Phylum_1 -> Genus_1 -> Species_1
    #   Phylum_1 -> Genus_1 -> Species_2
    #   Phylum_2 -> Genus_1 -> Species_3
    #
    # You see how the rank name Genus_1 is duplicated? Only the first two are
    # actually the same genus though. They two actual ones are in two different
    # phyla but they share the same name.
    #
    # This is what I call "bubbles" in the taxonomy. If you just treat a single
    # taxonomy column as an atomic unit, then you will get errors due to these
    # bubbles. So special care must be taken to handle them properly.

    mpd <- micropraxis(
      counts = matrix(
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
      ),
      taxonomy = data.frame(
        Phylum = c("Phylum_1", "Phylum_1", "Phylum_2", "Phylum_1"),
        Genus = c("Genus_1", "Genus_1", "Genus_1", "Genus_2"),
        Species = c("Species_1", "Species_2", "Species_3", "Species_4"),
        row.names = paste0("Feature_", 1:4)
      )
    )

    actual <- group_features_by_taxonomy(mpd, level = "Genus")

    expected <- micropraxis(
      counts = matrix(
        # fmt: skip
        c(
          # Phylum_1;Genus_1
          3, 30, 300,
          # Phylum_2;Genus_1
          3, 30, 300,
          # Phylum_1;Genus_2
          4, 40, 400
        ),
        byrow = FALSE,
        nrow = 3,
        ncol = 3,
        dimnames = list(
          paste0("Sample_", 1:3),
          c("Phylum_1;Genus_1", "Phylum_2;Genus_1", "Phylum_1;Genus_2")
        )
      ),
      taxonomy = data.frame(
        Phylum = c("Phylum_1", "Phylum_2", "Phylum_1"),
        Genus = c("Genus_1", "Genus_1", "Genus_2"),
        row.names = c(
          "Phylum_1;Genus_1",
          "Phylum_2;Genus_1",
          "Phylum_1;Genus_2"
        )
      )
    )
    state <- attr(expected, "micropraxis_state", exact = TRUE)
    state$features_grouped_by_taxonomy_level <- "Genus"
    attr(expected, "micropraxis_state") <- state

    expect_equal_ignoring(
      actual,
      expected,
      attributes = "micropraxis_provenance"
    )
  })

  test_that("it raises if 'level' isn't valid", {
    mpd <- example_data()

    test_that("level is not present in the taxonomy", {
      expect_error(
        group_features_by_taxonomy(mpd, level = "COLORS"),
        class = "micropraxis_argument_error"
      )
    })

    test_that("level is NULL", {
      expect_error(
        group_features_by_taxonomy(mpd, level = NULL),
        class = "micropraxis_argument_error"
      )
    })

    test_that("level is NA", {
      expect_error(
        group_features_by_taxonomy(mpd, level = NA),
        class = "micropraxis_argument_error"
      )
    })

    test_that("level has more than one value", {
      expect_error(
        group_features_by_taxonomy(mpd, level = c("Phylum", "Genus")),
        regexp = "single taxonomy level name",
        class = "micropraxis_argument_error"
      )
    })
  })

  test_that("state guards", {
    test_that("group_samples throws state_error when data is CLR-transformed", {
      x <- example_data() |> clr(log_base = 2)

      expect_error(
        group_features_by_taxonomy(x, level = "Genus"),
        class = "micropraxis_state_error"
      )
    })

    test_that("you're not allowed to group features if they have already been grouped", {
      x <- example_data() |> group_features_by_taxonomy(level = "Genus")
      expect_error(
        group_features_by_taxonomy(x, level = "Genus"),
        class = "micropraxis_state_error"
      )
    })
  })

  test_that("provenance tracking works", {
    x <- example_data()
    x$counts[1, 1] <- 0

    x <- x |>
      # Add in another step here so we can make sure we're not making a fresh
      # provenance object.
      replace_zeros_constant(zero_replacement_value = 0.5) |>
      group_features_by_taxonomy(level = "Genus")

    expect_length(provenance(x), 3)

    expect_provenance_step(
      x,
      step = "group_features_by_taxonomy",
      arguments = list(level = "Genus")
    )
  })
})

describe("taxonomy names containing the separator", {
  x <- micropraxis(
    counts = matrix(
      c(1, 10, 2, 20, 3, 30),
      nrow = 2,
      dimnames = list(c("s1", "s2"), c("f1", "f2", "f3"))
    ),
    taxonomy = data.frame(
      Phylum = c("P1", "P1", "P2"),
      Genus = c("G;1", "G2", "G;3"),
      row.names = c("f1", "f2", "f3")
    )
  )

  it("errors when a level being grouped has a name containing \";\"", {
    expect_error(
      object = group_features_by_taxonomy(x, level = "Genus"),
      regexp = "must not contain \";\", which separates levels in the grouped feature IDs; found \"G;1\", \"G;3\"",
      fixed = TRUE,
      class = "micropraxis_argument_error"
    )
  })

  it("ignores names containing \";\" in levels below the grouping level", {
    actual <- group_features_by_taxonomy(x, level = "Phylum")

    expect_identical(object = feature_ids(actual), expected = c("P1", "P2"))
  })
})

describe("unassigned (NA) taxonomy entries", {
  four_feature_counts <- function() {
    matrix(
      c(1, 10, 2, 20, 3, 30, 4, 40),
      nrow = 2,
      dimnames = list(c("s1", "s2"), paste0("f", 1:4))
    )
  }

  describe("when NA is the last level of the path", {
    # f1 and f2 are unassigned genera under the same phylum; f3 is unassigned
    # under a different phylum, so it is a different group (a bubble).
    x <- micropraxis(
      counts = four_feature_counts(),
      taxonomy = data.frame(
        Phylum = c("Bacillota", "Bacillota", "Pseudomonadota", "Bacillota"),
        Genus = c(NA, NA, NA, "Lactobacillus"),
        row.names = paste0("f", 1:4)
      )
    )

    actual <- group_features_by_taxonomy(x, level = "Genus")

    it("groups NA within its parent and keeps parents apart", {
      expect_identical(
        object = actual$counts,
        expected = matrix(
          c(3, 30, 3, 30, 4, 40),
          nrow = 2,
          dimnames = list(
            c("s1", "s2"),
            c("Bacillota;NA", "Pseudomonadota;NA", "Bacillota;Lactobacillus")
          )
        )
      )
    })

    it("keeps NA as NA in the grouped taxonomy", {
      expect_identical(
        object = actual$taxonomy,
        expected = matrix(
          c(
            "Bacillota",
            "Pseudomonadota",
            "Bacillota",
            NA,
            NA,
            "Lactobacillus"
          ),
          ncol = 2,
          dimnames = list(
            c("Bacillota;NA", "Pseudomonadota;NA", "Bacillota;Lactobacillus"),
            c("Phylum", "Genus")
          )
        )
      )
    })
  })

  describe("when NA is in the middle of the path", {
    it("groups by the full path, including the NA", {
      x <- micropraxis(
        counts = four_feature_counts(),
        taxonomy = data.frame(
          Domain = rep("Bacteria", 4),
          Phylum = c(NA, NA, NA, "Bacillota"),
          Class = c("Class_1", "Class_2", "Class_1", "Class_1"),
          row.names = paste0("f", 1:4)
        )
      )

      actual <- group_features_by_taxonomy(x, level = "Class")

      expect_identical(
        object = actual$counts,
        expected = matrix(
          c(4, 40, 2, 20, 4, 40),
          nrow = 2,
          dimnames = list(
            c("s1", "s2"),
            c(
              "Bacteria;NA;Class_1",
              "Bacteria;NA;Class_2",
              "Bacteria;Bacillota;Class_1"
            )
          )
        )
      )
    })
  })

  describe("when the taxonomy has both NA and the text \"NA\"", {
    # character(0) keeps the text "NA" from being turned into NA.
    x <- micropraxis(
      counts = four_feature_counts(),
      taxonomy = data.frame(
        Phylum = c("Bacillota", "Bacillota", "Bacillota", "Pseudomonadota"),
        Genus = c(NA, "NA", NA, "Escherichia"),
        row.names = paste0("f", 1:4)
      ),
      unassigned_taxonomy_labels = character(0)
    )

    it("errors when both are in the levels being grouped", {
      expect_error(
        object = group_features_by_taxonomy(x, level = "Genus"),
        regexp = "contains both NA and the text \"NA\"",
        fixed = TRUE,
        class = "micropraxis_argument_error"
      )
    })

    it("does not error when they are only in deeper levels", {
      expect_no_error(
        object = group_features_by_taxonomy(x, level = "Phylum")
      )
    })
  })
})

describe("empty-string taxonomy entries kept as names", {
  it("groups them like any other name", {
    # A trailing empty name is the case that splitting the feature IDs back
    # apart would lose, since strsplit() drops a trailing empty field.
    x <- micropraxis(
      counts = matrix(
        c(1, 10, 2, 20, 3, 30, 4, 40),
        nrow = 2,
        dimnames = list(c("s1", "s2"), paste0("f", 1:4))
      ),
      taxonomy = data.frame(
        Phylum = c("P1", "P1", "P2", "P2"),
        Genus = c("", "", "G1", ""),
        row.names = paste0("f", 1:4)
      ),
      unassigned_taxonomy_labels = character(0)
    )

    actual <- group_features_by_taxonomy(x, level = "Genus")

    expect_identical(
      object = actual$taxonomy,
      expected = matrix(
        c("P1", "P2", "P2", "", "G1", ""),
        ncol = 2,
        dimnames = list(c("P1;", "P2;G1", "P2;"), c("Phylum", "Genus"))
      )
    )
    expect_identical(
      object = actual$counts,
      expected = matrix(
        c(3, 30, 3, 30, 4, 40),
        nrow = 2,
        dimnames = list(c("s1", "s2"), c("P1;", "P2;G1", "P2;"))
      )
    )
  })
})

describe("when every feature shares the same path down to the level", {
  it("errors, since a dataset needs at least two features", {
    x <- micropraxis(
      counts = matrix(
        c(1, 10, 2, 20, 3, 30),
        nrow = 2,
        dimnames = list(c("s1", "s2"), c("f1", "f2", "f3"))
      ),
      taxonomy = data.frame(
        Domain = c("Bacteria", "Bacteria", "Bacteria"),
        Phylum = c("P1", "P1", "P2"),
        row.names = c("f1", "f2", "f3")
      )
    )

    expect_error(
      object = group_features_by_taxonomy(x, level = "Domain"),
      class = "micropraxis_argument_error"
    )
  })
})

describe("a dataset with a single sample", {
  it("returns a one-row counts matrix", {
    x <- micropraxis(
      counts = matrix(
        c(1, 2, 3),
        nrow = 1,
        dimnames = list("s1", c("f1", "f2", "f3"))
      ),
      taxonomy = data.frame(
        Phylum = c("P1", "P1", "P2"),
        row.names = c("f1", "f2", "f3")
      )
    )

    actual <- group_features_by_taxonomy(x, level = "Phylum")

    expect_identical(
      object = actual$counts,
      expected = matrix(
        c(3, 3),
        nrow = 1,
        dimnames = list("s1", c("P1", "P2"))
      )
    )
  })
})

test_that("factor data in the taxonomy is handled properly", {
  counts <- matrix(
    c(1, 2, 3, 4, 5, 6),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("f1", "f2", "f3"))
  )
  # The factor levels are deliberately not in the order the ranks appear, so
  # grouping on the level codes rather than the labels would give a different
  # result.
  with_factors <- micropraxis(
    counts = counts,
    taxonomy = data.frame(
      Phylum = factor(c("P1", "P1", "P2"), levels = c("P2", "P1")),
      row.names = c("f1", "f2", "f3")
    )
  )
  with_characters <- micropraxis(
    counts = counts,
    taxonomy = data.frame(
      Phylum = c("P1", "P1", "P2"),
      row.names = c("f1", "f2", "f3")
    )
  )

  expect_identical(
    object = group_features_by_taxonomy(with_factors, level = "Phylum")$counts,
    expected = group_features_by_taxonomy(
      with_characters,
      level = "Phylum"
    )$counts
  )
})

describe("input validation", {
  it("errors when the user has corrupted the dataset", {
    x <- micropraxis(
      counts = test_counts(),
      sample_data = test_sample_data(),
      taxonomy = test_taxonomy_data()
    )
    # counts is a public field, so users can edit it in place. The edit leaves
    # it out of step with the stored sample IDs, which validation catches.
    rownames(x$counts)[1] <- "not_a_sample"

    expect_error(
      group_features_by_taxonomy(x, level = "Genus"),
      class = "micropraxis_argument_error"
    )
  })
})

describe("s3 method", {
  it("throws dispatch error for community estimates objects", {
    x <- micropraxis(
      counts = test_counts(),
      sample_data = test_sample_data(),
      taxonomy = test_taxonomy_data()
    ) |>
      test_divnet_community_estimates(~group)

    expect_error(
      group_features_by_taxonomy(x, level = "Genus"),
      class = "micropraxis_dispatch_error"
    )
  })
})

describe("errors from group_features_by_taxonomy()", {
  it("name group_features_by_taxonomy() as the call", {
    x <- micropraxis(counts = test_counts(), taxonomy = test_taxonomy_data())

    error <- expect_error(
      group_features_by_taxonomy(x, level = "Species"),
      regexp = "`level` must be present in the taxonomy",
      class = "micropraxis_argument_error"
    )

    expect_identical(
      object = error$call[[1]],
      expected = quote(group_features_by_taxonomy)
    )
  })
})
