# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("PCA", {
  describe("running on CLR-transformed micropraxis objects", {
    x <- micropraxis(
      counts = moving_pictures$counts[, 1:10],
      sample_data = moving_pictures$sample_data
    ) |>
      replace_zeros_constant(0.5) |>
      clr(log_base = 2)

    it("has the correct class hierarchy", {
      result <- pca(x)

      expect_s3_class(result, "micropraxis_pca")
      expect_s3_class(result, "micropraxis")
    })

    # Every list element is a public field, so changing these names is a
    # versioned change and must be deliberate.
    it("has exactly the fields sample_scores and proportion_explained", {
      expect_named(
        object = unclass(pca(x)),
        expected = c("sample_scores", "proportion_explained")
      )
    })
  })
})

describe("PCA provenance", {
  it("records the call as written", {
    result <- micropraxis(counts = test_counts()) |>
      replace_zeros_constant(zero_replacement_value = 0.5) |>
      clr(log_base = 2) |>
      pca()

    output <- capture.output(print(provenance(result)))

    expect_identical(object = output[length(output)], expected = "  pca() ")
  })
})

describe("PCA proportion of variance explained", {
  mpd <- micropraxis(
    counts = moving_pictures$counts[, 1:10],
    sample_data = moving_pictures$sample_data
  ) |>
    replace_zeros_constant(0.5)

  describe("on CLR-transformed micropraxis objects", {
    x <- clr(mpd, log_base = 2)
    result <- pca(x)

    it("matches the eigenvalue shares of the CLR counts", {
      eigenvalues <- stats::prcomp(x$counts)$sdev^2

      expect_equal(
        object = unname(result$proportion_explained),
        expected = eigenvalues / sum(eigenvalues)
      )
    })

    it("has one entry per PC, named like the score columns", {
      expect_equal(
        object = names(result$proportion_explained),
        expected = colnames(result$sample_scores)
      )
    })

    it("sums to 1", {
      expect_equal(object = sum(result$proportion_explained), expected = 1)
    })
  })

  describe("when fewer PCs are kept than are available", {
    data <- clr(mpd, log_base = 2)$counts
    result <- do_pca(data, scale_data = FALSE, max_pc = 3)

    it("is truncated to match the score columns", {
      expect_equal(
        object = names(result$proportion_explained),
        expected = colnames(result$pc_scores)
      )
    })

    it("keeps the total variance of all PCs as the denominator", {
      eigenvalues <- stats::prcomp(data)$sdev^2

      expect_equal(
        object = unname(result$proportion_explained),
        expected = (eigenvalues / sum(eigenvalues))[1:3]
      )
    })
  })

  describe("when the data have zero total variance", {
    it("reports a data error when every sample is identical", {
      counts <- matrix(
        c(5, 10, 20),
        nrow = 3,
        ncol = 3,
        byrow = TRUE,
        dimnames = list(c("s1", "s2", "s3"), c("f1", "f2", "f3"))
      )
      x <- micropraxis(counts = counts) |> clr(log_base = 2)

      expect_error(
        pca(x),
        regexp = "zero total variance",
        class = "micropraxis_data_error"
      )
    })
  })
})

describe("PCA object invariants", {
  sample_scores <- matrix(
    c(1, -1, 0.5, -0.5),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("pc1", "pc2"))
  )
  make_pca <- function(proportion_explained) {
    new_pca(
      sample_scores = sample_scores,
      proportion_explained = proportion_explained,
      provenance = new_provenance()
    )
  }

  it("accepts proportions matching the score columns", {
    expect_no_error(audit_pca(make_pca(c(pc1 = 0.8, pc2 = 0.2))))
  })

  it("rejects proportions of the wrong length", {
    expect_error(
      audit_pca(make_pca(c(pc1 = 1))),
      regexp = "length of proportion_explained",
      class = "micropraxis_internal_error"
    )
  })

  it("rejects proportions whose names do not match the score columns", {
    expect_error(
      audit_pca(make_pca(c(A = 0.8, B = 0.2))),
      regexp = "names\\(proportion_explained\\)",
      class = "micropraxis_internal_error"
    )
  })

  it("rejects negative proportions", {
    expect_error(
      audit_pca(make_pca(c(pc1 = 1.2, pc2 = -0.2))),
      regexp = "non-negative",
      class = "micropraxis_internal_error"
    )
  })

  it("rejects proportions summing to more than 1", {
    expect_error(
      audit_pca(make_pca(c(pc1 = 0.8, pc2 = 0.3))),
      regexp = "sum to more than 1",
      class = "micropraxis_internal_error"
    )
  })
})

describe("as.data.frame for PCA results", {
  sample_scores <- matrix(
    c(1, -1, 0.5, -0.5),
    nrow = 2,
    dimnames = list(c("s1", "s2"), c("pc1", "pc2"))
  )

  describe("for a PCA result", {
    x <- new_pca(
      sample_scores = sample_scores,
      proportion_explained = c(pc1 = 0.8, pc2 = 0.2),
      provenance = new_provenance()
    )

    it("has one row per sample with a sample_id column and the scores", {
      expect_identical(
        object = as.data.frame(x),
        expected = data.frame(
          sample_id = c("s1", "s2"),
          pc1 = c(1, -1),
          pc2 = c(0.5, -0.5)
        )
      )
    })

    it("uses the given row names", {
      expect_identical(
        object = rownames(as.data.frame(x, row.names = c("a", "b"))),
        expected = c("a", "b")
      )
    })
  })

  it("matches the scores of a PCA run on real data", {
    result <- test_dataset_clr() |> pca()

    df <- as.data.frame(result)
    scores <- as.matrix(df[, -1, drop = FALSE])
    rownames(scores) <- df$sample_id

    expect_identical(object = scores, expected = result$sample_scores)
  })
})

describe("errors from pca()", {
  it("name pca() as the call when the data have zero total variance", {
    counts <- matrix(
      c(5, 10, 20),
      nrow = 3,
      ncol = 3,
      byrow = TRUE,
      dimnames = list(c("s1", "s2", "s3"), c("f1", "f2", "f3"))
    )
    x <- micropraxis(counts = counts) |> clr(log_base = 2)

    error <- expect_error(
      pca(x),
      regexp = "zero total variance",
      class = "micropraxis_data_error"
    )

    expect_identical(object = error$call[[1]], expected = quote(pca))
  })
})
