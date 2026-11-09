describe("log_base on mpd objects", {
  x <- micropraxis(counts = test_counts(), sample_data = test_sample_data())

  it("returns NULL on a fresh mpd object", {
    expect_null(log_base(x))
    expect_null(log_base(x$state))
  })

  it("reports a dispatch error for unsupported objects", {
    expect_error(
      log_base(list()),
      regexp = "log_base.*list",
      class = "micropraxis_dispatch_error"
    )
  })

  describe("when data type is CLR transformed", {
    x <- x |> replace_zeros_pseudocount(1)

    it("returns 2 if log transform used base 2", {
      result <- x |> clr(base = 2) |> log_base()

      expect_equal(result, 2)
    })

    it("returns 2 if log transform used base e", {
      result <- x |> clr(base = exp(1)) |> log_base()
      expect_equal(result, exp(1))
    })

    it("returns 2 if log transform used base 10", {
      result <- x |> clr(base = 10) |> log_base()
      expect_equal(result, 10)
    })
  })
})

describe("log_base on community estimates", {
  constructors <- list(
    new_dirichlet_community_estimates,
    new_divnet_community_estimates
  )

  make_estimates <- function(constructor, data_type, log_base = NULL) {
    estimate <- matrix(
      c(0.4, 0.6, 0.7, 0.3),
      nrow = 2,
      dimnames = list(
        c("sample_1", "sample_2"),
        c("feature_1", "feature_2")
      )
    )

    constructor(
      community_estimate = estimate,
      replicates = list(estimate),
      data_type = data_type,
      log_base = log_base,
      sample_ids = rownames(estimate),
      feature_ids = colnames(estimate),
      sample_data = NULL,
      provenance = new_provenance()
    )
  }

  it("returns NULL when the CLR base has not been set", {
    for (constructor in constructors) {
      expect_null(log_base(make_estimates(constructor, "proportions")))
    }
  })
})
