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

    # TODO: does it have to be a data frame or can it be a matrix?
    # NOTE: this one doesn't have any of the weird/tricky cases. Specific tests will handle those.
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
      Species = paste0("Species_", 1:6)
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

  # TODO: rowname weirdness when there are duplicate tax names?

  test_that("grouping works", {
    mpd <- example_data()

    test_that("grouping by phylum", {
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
        taxonomy = mpd$taxonomy
      )

      result <- group_features_by_taxonomy(mpd, level = "Phylum")

      expect_equal(result$counts, expected$counts)
    })

    test_that("grouping by genus", {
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
            paste0("Genus_", 1:5)
          )
        ),
        # These two stay the same
        sample_data = mpd$sample_data,
        taxonomy = mpd$taxonomy
      )

      result <- group_features_by_taxonomy(mpd, level = "Genus")

      expect_equal(result$counts, expected$counts)
    })

    test_that("grouping by species", {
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
            paste0("Species_", 1:6)
          )
        ),
        # These two stay the same
        sample_data = mpd$sample_data,
        taxonomy = mpd$taxonomy
      )

      result <- group_features_by_taxonomy(mpd, level = "Species")

      expect_equal(result$counts, expected$counts)
    })
  })

  test_that("it raises if 'level' isn't valid", {
    mpd <- example_data()

    test_that("level is not present in the taxonomy", {
      expect_error(
        group_features_by_taxonomy(mpd, level = "COLORS"),
        class = "micropraxis_assertion_error"
      )
    })

    test_that("level is NULL", {
      expect_error(
        group_features_by_taxonomy(mpd, level = NULL),
        class = "micropraxis_assertion_error"
      )
    })

    test_that("level is NA", {
      expect_error(
        group_features_by_taxonomy(mpd, level = NA),
        class = "micropraxis_assertion_error"
      )
    })
  })

  test_that("state guards", {
    test_that("group_samples throws state_error when data is CLR-transformed", {
      x <- example_data() |> clr(base = 2)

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
      replace_zeros_pseudocount(value = 0.5) |>
      group_features_by_taxonomy(level = "Genus")

    expect_length(x$provenance, 2)

    expect_provenance_step(
      x,
      step = "group_features_by_taxonomy",
      args = list(level = "Genus")
    )
  })
})
