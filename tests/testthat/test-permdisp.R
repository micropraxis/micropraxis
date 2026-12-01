# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("split_by_variable", {
  it("works if one of the levels only has a single row in the data", {
    data <- matrix(
      # fmt: skip
      c(
        # sample 1
        1, 10,
        # sample 2
        2, 20,
        # sample 3
        3, 30
      ),
      nrow = 3,
      ncol = 2,
      byrow = TRUE,
      dimnames = list(
        Sample = c("Sample_1", "Sample_2", "Sample_3"),
        Feature = c("Feature_1", "Feature_2")
      )
    )

    metadata <- data.frame(
      group = c("A", "B", "B"),
      row.names = c("Sample_1", "Sample_2", "Sample_3")
    )

    result <- split_by_variable(data, metadata, "group")

    expect_equal(length(result), 2)
    # It doesn't collapse anything down to a vector
    expect_s3_class(result[[1]], "data.frame")
    expect_s3_class(result[[2]], "data.frame")

    expect_equal(
      result[[1]],
      data.frame(
        Feature_1 = 1,
        Feature_2 = 10,
        row.names = "Sample_1"
      )
    )

    expect_equal(
      result[[2]],
      data.frame(
        Feature_1 = c(2, 3),
        Feature_2 = c(20, 30),
        row.names = c("Sample_2", "Sample_3")
      )
    )
  })

  describe("when there are more samples and groups in metadata than in data", {
    it("only includes samples and levels in the actual data", {
      data <- matrix(
        # fmt: skip
        c(
          # sample 1
          1, 10,
          # sample 2
          2, 20,
          # sample 3
          3, 30
        ),
        nrow = 3,
        ncol = 2,
        byrow = TRUE,
        dimnames = list(
          Sample = c("Sample_1", "Sample_2", "Sample_3"),
          Feature = c("Feature_1", "Feature_2")
        )
      )

      metadata <- data.frame(
        group = c("A", "B", "B", "C"),
        row.names = c("Sample_1", "Sample_2", "Sample_3", "Sample_4")
      )

      result <- split_by_variable(data, metadata, "group")

      expect_equal(length(result), 2)

      expect_equal(
        result[[1]],
        data.frame(
          Feature_1 = 1,
          Feature_2 = 10,
          row.names = "Sample_1"
        )
      )

      expect_equal(
        result[[2]],
        data.frame(
          Feature_1 = c(2, 3),
          Feature_2 = c(20, 30),
          row.names = c("Sample_2", "Sample_3")
        )
      )

      # TODO: pull this out into its own assertion (it)
      # only includes present levels in the names
      expect_equal(names(result), c("A", "B"))
    })
  })

  describe("when there are samples in the data not present in the metadata", {
    it("throws", {
      data <- matrix(
        # fmt: skip
        c(
          # sample 1
          1, 10,
          # sample 2
          2, 20,
          # sample 3
          3, 30,
          # sample 4
          4, 40
        ),
        nrow = 4,
        ncol = 2,
        byrow = TRUE,
        dimnames = list(
          Sample = c("Sample_1", "Sample_2", "Sample_3", "Sample_4"),
          Feature = c("Feature_1", "Feature_2")
        )
      )

      metadata <- data.frame(
        group = c("A", "B", "B"),
        row.names = c("Sample_1", "Sample_2", "Sample_3")
      )

      expect_error(
        split_by_variable(data, metadata, "group"),
        class = "micropraxis_internal_error"
      )
    })
  })
})


describe("permdisp", {
  example_dataset <- micropraxis(
    counts = moving_pictures$counts[, 1:20],
    sample_data = moving_pictures$sample_data
  )

  describe("with micropraxis objects", {
    x <- example_dataset |>
      replace_zeros_constant(0.5) |>
      clr(log_base = exp(1))

    it("has the correct class hierarchy", {
      result <- permdisp(
        x,
        grouping_variable = "body_site",
        permutation_count = 10,
        ordination_maximum_dimensions = 10
      )

      expect_s3_class(result, "micropraxis_permdisp")
      expect_s3_class(result, "micropraxis")
      # Semi silly test, but ensures we're at least using the p_value helper to
      # get the same correction for both this and the permanova test.
      expect_equal(
        object = result$p_value,
        expected = do_p_value(
          f_value = result$f_value,
          f_null = result$f_value_null_distribution
        )
      )
    })

    # Every list element is a public field, so changing these names is a
    # versioned change and must be deliberate.
    it("has exactly the documented fields", {
      result <- permdisp(
        x,
        grouping_variable = "body_site",
        permutation_count = 10,
        ordination_maximum_dimensions = 10
      )

      expect_named(
        object = unclass(result),
        expected = c(
          "sample_scores",
          "centroids",
          "group_distances",
          "f_value",
          "f_value_null_distribution",
          "p_value"
        )
      )
    })

    # Columns of a returned data frame are public fields too.
    it("has exactly the documented group_distances columns", {
      result <- permdisp(
        x,
        grouping_variable = "body_site",
        permutation_count = 10,
        ordination_maximum_dimensions = 10
      )

      expect_named(
        object = result$group_distances,
        expected = c("group", "distance")
      )
    })

    # moving_pictures is sorted by body site, so in its own order, sample order
    # and group order agree. Reversed, they don't.
    it("has the sample IDs as group_distances row names, in sample order", {
      reversed_ids <- rev(rownames(moving_pictures$sample_data))
      reversed <- micropraxis(
        counts = moving_pictures$counts[reversed_ids, 1:20, drop = FALSE],
        sample_data = moving_pictures$sample_data[reversed_ids, , drop = FALSE]
      ) |>
        replace_zeros_constant(0.5) |>
        clr(log_base = exp(1))

      result <- permdisp(
        reversed,
        grouping_variable = "body_site",
        permutation_count = 10,
        ordination_maximum_dimensions = 10
      )

      expect_identical(
        object = rownames(result$group_distances),
        expected = sample_ids(reversed)
      )
    })
  })

  describe("when ordination_maximum_dimensions exceeds the axes the data span", {
    # CLR values of four features span three dimensions, so axes four and five
    # have eigenvalues that are zero up to rounding error. Whether those come
    # out slightly positive or slightly negative depends on the platform.
    #
    # (The CLR values of a sample sum to zero, so n features span at most
    # n - 1 dimensions.)
    counts <- matrix(
      # fmt: skip
      c(
        10, 20, 30, 40,
        12, 18, 35, 30,
        25, 5, 40, 22,
        50, 10, 5, 8,
        30, 40, 2, 15,
        60, 3, 9, 30
      ),
      nrow = 6,
      byrow = TRUE,
      dimnames = list(paste0("sample_", 1:6), paste0("feature_", 1:4))
    )
    sample_data <- data.frame(
      group = c("a", "a", "a", "b", "b", "b"),
      row.names = paste0("sample_", 1:6)
    )
    x <- micropraxis(counts = counts, sample_data = sample_data) |>
      clr(log_base = exp(1))

    it("drops the extra axes without warning", {
      expect_no_warning(
        result <- permdisp(
          x,
          grouping_variable = "group",
          permutation_count = 10,
          ordination_maximum_dimensions = 5
        )
      )

      expect_equal(object = ncol(result$sample_scores), expected = 3)
      expect_equal(object = ncol(result$centroids), expected = 3)
    })

    it("gives the same F as keeping only the axes the data span", {
      result_five <- permdisp(
        x,
        grouping_variable = "group",
        permutation_count = 10,
        ordination_maximum_dimensions = 5
      )
      result_three <- permdisp(
        x,
        grouping_variable = "group",
        permutation_count = 10,
        ordination_maximum_dimensions = 3
      )

      expect_equal(
        object = result_five$f_value,
        expected = result_three$f_value
      )
    })
  })

  describe("when the ordination has a single axis", {
    it("returns the centroids as a one-column matrix", {
      x <- example_dataset |>
        replace_zeros_constant(0.5) |>
        clr(log_base = exp(1))

      result <- permdisp(
        x,
        grouping_variable = "body_site",
        permutation_count = 10,
        ordination_maximum_dimensions = 1
      )

      # One row for each of Gut, LeftPalm, RightPalm, and Tongue.
      expect_equal(object = dim(result$centroids), expected = c(4L, 1L))
    })
  })

  describe("grouping variable requirements", {
    # Moving pictures samples: L1S8, L1S57, and L1S76 are gut; L2S155, L2S175,
    # and L2S204 are LeftPalm.
    #
    # The pseudocount goes on the raw counts because small subsets have
    # all-zero features (rejected by micropraxis()), and once those are
    # dropped a single sample may have no zeros left to replace. Only the
    # grouping checks are under test, so the values don't matter.
    clr_subset <- function(sample_ids) {
      micropraxis(
        counts = moving_pictures$counts[sample_ids, , drop = FALSE] + 0.5,
        sample_data = moving_pictures$sample_data[sample_ids, , drop = FALSE]
      ) |>
        clr(log_base = exp(1))
    }

    describe("when the grouping variable has only one level", {
      it("fails with a single sample", {
        x <- clr_subset("L1S8")

        expect_error(
          permdisp(
            x,
            grouping_variable = "body_site",
            permutation_count = 10,
            ordination_maximum_dimensions = 10
          ),
          regexp = "at least 2 levels",
          class = "micropraxis_argument_error"
        )
      })

      it("fails with multiple samples", {
        x <- clr_subset(c("L1S8", "L1S57"))

        expect_error(
          permdisp(
            x,
            grouping_variable = "body_site",
            permutation_count = 10,
            ordination_maximum_dimensions = 10
          ),
          regexp = "at least 2 levels",
          class = "micropraxis_argument_error"
        )
      })
    })

    describe("when the grouping variable has two levels", {
      it("fails and names both levels if each has only one sample", {
        x <- clr_subset(c("L1S8", "L2S155"))

        expect_error(
          permdisp(
            x,
            grouping_variable = "body_site",
            permutation_count = 10,
            ordination_maximum_dimensions = 10
          ),
          regexp = "Gut, LeftPalm",
          class = "micropraxis_argument_error"
        )
      })

      it("fails and names the level if only one level has two samples", {
        x <- clr_subset(c("L1S8", "L1S57", "L1S76", "L2S155", "L2S175"))

        expect_error(
          permdisp(
            x,
            grouping_variable = "body_site",
            permutation_count = 10,
            ordination_maximum_dimensions = 10
          ),
          regexp = "didn't: LeftPalm$",
          class = "micropraxis_argument_error"
        )
      })

      it("runs when each level has at least three samples", {
        x <- clr_subset(
          c("L1S8", "L1S57", "L1S76", "L2S155", "L2S175", "L2S204")
        )

        # The ANOVA warns a lot on so few samples; only errors are under test.
        expect_no_error(suppressWarnings(permdisp(
          x,
          grouping_variable = "body_site",
          permutation_count = 10,
          ordination_maximum_dimensions = 10
        )))
      })
    })

    it("fails when the grouping variable is not a sample data column", {
      x <- example_dataset |>
        replace_zeros_constant(0.5) |>
        clr(log_base = exp(1))

      expect_error(
        permdisp(
          x,
          grouping_variable = "nope",
          permutation_count = 10,
          ordination_maximum_dimensions = 10
        ),
        regexp = "not a column of the sample data: nope",
        class = "micropraxis_argument_error"
      )
    })

    # unique() used to count NA as a level while table() and split() dropped
    # it, so the NA samples silently fell out of the test.
    it("fails when the grouping variable has NA values", {
      sample_data <- example_dataset$sample_data
      sample_data$body_site[[1]] <- NA
      x <- micropraxis(
        counts = example_dataset$counts,
        sample_data = sample_data
      ) |>
        replace_zeros_constant(0.5) |>
        clr(log_base = exp(1))

      expect_error(
        permdisp(
          x,
          grouping_variable = "body_site",
          permutation_count = 10,
          ordination_maximum_dimensions = 10
        ),
        regexp = "has NA values: body_site",
        class = "micropraxis_argument_error"
      )
    })
  })

  describe("when every sample is identical", {
    it("reports a data error, since the ordination has no axes", {
      counts <- matrix(
        c(5, 10, 20),
        nrow = 6,
        ncol = 3,
        byrow = TRUE,
        dimnames = list(paste0("s", 1:6), c("f1", "f2", "f3"))
      )
      sample_data <- data.frame(
        group = rep(c("a", "b"), each = 3),
        row.names = rownames(counts)
      )
      x <- micropraxis(counts, sample_data = sample_data) |> clr(log_base = 2)

      expect_error(
        permdisp(
          x,
          grouping_variable = "group",
          permutation_count = 9,
          ordination_maximum_dimensions = 2
        ),
        regexp = "samples do not differ",
        class = "micropraxis_data_error"
      )
    })
  })

  # An unused level, as select_samples() can leave, used to be reported as a
  # level with too few samples.
  describe("when the grouping variable is a factor with an unused level", {
    sample_data <- example_dataset$sample_data
    sample_data$body_site_factor <- factor(
      sample_data$body_site,
      levels = c(unique(sample_data$body_site), "unused")
    )
    x <- micropraxis(
      counts = example_dataset$counts,
      sample_data = sample_data
    ) |>
      replace_zeros_constant(0.5) |>
      clr(log_base = exp(1))

    by_factor <- permdisp(
      x,
      grouping_variable = "body_site_factor",
      permutation_count = 10,
      ordination_maximum_dimensions = 10
    )
    by_character <- permdisp(
      x,
      grouping_variable = "body_site",
      permutation_count = 10,
      ordination_maximum_dimensions = 10
    )

    it("gives the same F as the levels that are used", {
      expect_equal(object = by_factor$f_value, expected = by_character$f_value)
    })

    it("has a centroid only for the levels that are used", {
      expect_equal(
        object = rownames(by_factor$centroids),
        expected = rownames(by_character$centroids)
      )
    })
  })

  describe("count argument requirements", {
    x <- example_dataset |>
      replace_zeros_constant(0.5) |>
      clr(log_base = exp(1))

    # Zero permutations used to give a p-value of 1.
    it("fails when permutation_count is 0", {
      expect_error(
        permdisp(
          x,
          grouping_variable = "body_site",
          permutation_count = 0,
          ordination_maximum_dimensions = 10
        ),
        regexp = "permutation_count must be a whole number of at least 1",
        class = "micropraxis_argument_error"
      )
    })

    # This used to reach an internal error, reported as a package bug.
    it("fails when ordination_maximum_dimensions is 0", {
      expect_error(
        permdisp(
          x,
          grouping_variable = "body_site",
          permutation_count = 10,
          ordination_maximum_dimensions = 0
        ),
        regexp = "ordination_maximum_dimensions must be a whole number",
        class = "micropraxis_argument_error"
      )
    })

    # min() against the sample count used to pass NA straight through.
    it("fails when ordination_maximum_dimensions is NA", {
      expect_error(
        permdisp(
          x,
          grouping_variable = "body_site",
          permutation_count = 10,
          ordination_maximum_dimensions = NA_real_
        ),
        regexp = "ordination_maximum_dimensions must be a whole number",
        class = "micropraxis_argument_error"
      )
    })
  })

  describe("with divnet community estimates", {
    it("throws a dispatch error", {
      x <- make_clr_community_estimates(method = "divnet")

      expect_error(
        permdisp(
          x,
          grouping_variable = "body_site",
          permutation_count = 10,
          ordination_maximum_dimensions = 10
        ),
        class = "micropraxis_dispatch_error"
      )
    })
  })
})

describe("dispersion_f_value", {
  # Points on a line. Group a is 0, 1, 2 with centroid 1, and group b is 10,
  # 13, 16 with centroid 13, so the distances to the centroids are 1, 0, 1 and
  # 3, 0, 3. Their group means are 2/3 and 2, and the grand mean is 4/3.
  #
  #   between-group SS = 3 * (2/3 - 4/3)^2 + 3 * (2 - 4/3)^2 = 8/3, on 1 df
  #   within-group SS = (1/9 + 4/9 + 1/9) + (1 + 4 + 1) = 20/3, on 4 df
  #   F = (8/3 / 1) / (20/3 / 4) = 1.6
  it("is the ANOVA F of the distances to the group centroids", {
    points <- matrix(c(0, 1, 2, 10, 13, 16), ncol = 1)
    groups <- c("a", "a", "a", "b", "b", "b")

    expect_equal(object = dispersion_f_value(points, groups), expected = 1.6)
  })

  it("measures each sample from its own group's centroid in any sample order", {
    # The same points and groups as above, with the groups interleaved.
    points <- matrix(c(0, 10, 1, 13, 2, 16), ncol = 1)
    groups <- c("a", "b", "a", "b", "a", "b")

    expect_equal(object = dispersion_f_value(points, groups), expected = 1.6)
  })
})

describe("do_cmdscale", {
  # Three points 2 apart, each 1 from a fourth point. These distances are not
  # Euclidean. The three points form an equilateral triangle with side 2, and
  # the point closest to all three corners at once is the triangle's center,
  # 2 / sqrt(3) (about 1.15) from each. Leaving the triangle's plane only moves
  # a point farther from the corners, so no Euclidean space has a point 1 from
  # all three.
  #
  # Classical scaling shows distances that are not Euclidean as negative
  # eigenvalues. Here the eigenvalues are 2, 2, zero up to rounding error, and
  # -0.25.
  non_euclidean_distances <- stats::as.dist(matrix(
    # fmt: skip
    c(
      0, 2, 2, 1,
      2, 0, 2, 1,
      2, 2, 0, 1,
      1, 1, 1, 0
    ),
    nrow = 4
  ))

  it("drops the axis whose eigenvalue is zero up to rounding error", {
    # The negative eigenvalue warns; that is tested below.
    result <- suppressWarnings(
      do_cmdscale(non_euclidean_distances, max_dimensions = 3, call = NULL)
    )

    expect_equal(object = result$eig, expected = c(2, 2))
    expect_equal(object = ncol(result$points), expected = 2)
  })

  it("warns about a negative eigenvalue beyond the axes asked for", {
    # The negative eigenvalue is the fourth, and only two axes are asked for.
    expect_warning(
      do_cmdscale(non_euclidean_distances, max_dimensions = 2, call = NULL),
      class = "micropraxis_warning"
    )
  })
})

describe("errors from permdisp()", {
  it("name permdisp() as the call", {
    x <- micropraxis(counts = test_counts()) |>
      replace_zeros_constant(zero_replacement_value = 0.5) |>
      clr(log_base = 2)

    error <- expect_error(
      permdisp(
        x,
        grouping_variable = "nope",
        permutation_count = 3,
        ordination_maximum_dimensions = 2
      ),
      regexp = "not a column of the sample data: nope",
      class = "micropraxis_argument_error"
    )

    expect_identical(object = error$call[[1]], expected = quote(permdisp))
  })
})

# Reference test (for checking reproducibility commitments): pins the output for
# a fixed input and seed, and the number and order of random draws through the
# next runif(1). A change here will needs a major bump. 
# 
# Outputs were computed manually. They're inline as magic numbers b/c we are
# pinning the results.
describe("reference output", {
  it("matches the pinned values for a fixed seed", {
    set.seed(1)
    result <- permdisp(
      reference_clr_dataset(),
      grouping_variable = "group",
      permutation_count = 5,
      ordination_maximum_dimensions = 3
    )
    next_draw <- runif(1)

    expect_equal(
      object = result$f_value,
      expected = 0.02023382432,
      tolerance = 1e-6
    )
    expect_equal(
      object = result$f_value_null_distribution,
      expected = c(
        0.2702480475,
        0.6354763190,
        0.06462661120,
        0.02266783530,
        2.412811840e-06
      ),
      tolerance = 1e-6
    )
    expect_equal(object = result$p_value, expected = 5 / 6, tolerance = 1e-6)
    expect_identical(object = next_draw, expected = 0.18621760141104460)
  })
})

# The documentation says permdisp() follows scikit-bio's test = "centroid". The
# expected values are scikit-bio's, written by data-raw/oracles/scikit_bio.py
# (`just generate_scikit_bio_oracle`). Only the observed F and the distances
# behind it are compared, since the permuted F values depend on each package's
# random number generator. The distances, unlike the ordination coordinates, do
# not depend on the sign each package gives an axis.
#
# The oracle data span 5 dimensions (6 features, minus one for the CLR).
describe("agreement with scikit-bio", {
  x <- scikit_bio_oracle_dataset()
  expected <- utils::read.delim(
    test_path("fixtures", "scikit_bio", "permdisp.tsv")
  )
  expected_distances <- utils::read.delim(
    test_path("fixtures", "scikit_bio", "permdisp_distances.tsv")
  )

  describe("when the ordination keeps fewer axes than the data span", {
    result <- permdisp(
      x,
      grouping_variable = "unequal_groups",
      permutation_count = 1,
      ordination_maximum_dimensions = 2
    )

    it("gives scikit-bio's F", {
      expect_equal(
        object = result$f_value,
        expected = expected$f_value[expected$dimensions == 2]
      )
    })

    it("gives scikit-bio's distances to the group centroids", {
      reference <- expected_distances[
        expected_distances$dimensions == 2, ,
        drop = FALSE
      ]
      expect_equal(
        object = result$group_distances,
        expected = data.frame(
          group = reference$group,
          distance = reference$distance,
          row.names = reference$sample_id
        )
      )
    })
  })

  # scikit-bio keeps the axes the data do not span, with zero coordinates,
  # where permdisp() drops them. Neither changes the distances.
  describe("when the ordination may keep more axes than the data span", {
    result <- permdisp(
      x,
      grouping_variable = "unequal_groups",
      permutation_count = 1,
      ordination_maximum_dimensions = 10
    )

    it("gives scikit-bio's F", {
      expect_equal(
        object = result$f_value,
        expected = expected$f_value[expected$dimensions == 10]
      )
    })

    it("gives scikit-bio's distances to the group centroids", {
      reference <- expected_distances[
        expected_distances$dimensions == 10, ,
        drop = FALSE
      ]
      expect_equal(
        object = result$group_distances,
        expected = data.frame(
          group = reference$group,
          distance = reference$distance,
          row.names = reference$sample_id
        )
      )
    })
  })
})
