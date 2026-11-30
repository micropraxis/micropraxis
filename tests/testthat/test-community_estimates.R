# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("community estimates log base invariant", {
  constructors <- list(
    new_divnet_community_estimates
  )

  make_estimates <- function(constructor, data_type, log_base) {
    estimate <- matrix(
      c(0.4, 0.6, 0.7, 0.3),
      nrow = 2,
      dimnames = list(
        c("sample_1", "sample_2"),
        c("feature_1", "feature_2")
      )
    )

    arguments <- list(
      community_estimate = estimate,
      replicates = list(estimate),
      data_type = data_type,
      sample_ids = rownames(estimate),
      feature_ids = colnames(estimate),
      sample_data = NULL,
      provenance = new_provenance()
    )
    if (!missing(log_base)) {
      arguments$log_base <- log_base
    }

    do.call(constructor, arguments)
  }

  it("defaults the log base to NULL for proportion estimates", {
    for (constructor in constructors) {
      estimates <- make_estimates(constructor, data_type = "proportions")

      expect_null(log_base(estimates))
      expect_no_error(validate_community_estimates(estimates, call = NULL))
    }
  })

  it("requires a valid log base exactly when estimates are CLR transformed", {
    for (constructor in constructors) {
      clr_without_base <- make_estimates(constructor, data_type = "clr")
      proportions_with_base <- make_estimates(
        constructor,
        data_type = "proportions",
        log_base = 2
      )

      expect_error(
        validate_community_estimates(clr_without_base, call = NULL),
        class = "micropraxis_assertion_error"
      )
      expect_error(
        audit_community_estimates(clr_without_base),
        class = "micropraxis_internal_error"
      )
      expect_error(
        validate_community_estimates(proportions_with_base, call = NULL),
        class = "micropraxis_assertion_error"
      )
      expect_error(
        audit_community_estimates(proportions_with_base),
        class = "micropraxis_internal_error"
      )

      valid_clr <- make_estimates(
        constructor,
        data_type = "clr",
        log_base = 10
      )
      expect_no_error(validate_community_estimates(valid_clr, call = NULL))
    }
  })

  it("rejects invalid bases on CLR estimates", {
    invalid_bases <- list(0, 1, -2, NA_real_, Inf, c(2, 10), "2", 2 + 1i)

    for (constructor in constructors) {
      for (base in invalid_bases) {
        estimates <- make_estimates(
          constructor,
          data_type = "clr",
          log_base = base
        )

        expect_error(
          validate_community_estimates(estimates, call = NULL),
          class = "micropraxis_assertion_error"
        )
        expect_error(
          audit_community_estimates(estimates),
          class = "micropraxis_internal_error"
        )
      }
    }
  })
})

describe("validating community estimates passed to a public function", {
  it("names the generic the user called in the error", {
    estimates <- make_clr_community_estimates("divnet")
    attr(estimates, "micropraxis_log_base") <- NULL

    error <- expect_error(
      aitchison_distance(estimates),
      regexp = "log_base must be a finite positive number",
      class = "micropraxis_assertion_error"
    )

    expect_identical(
      object = error$call[[1]],
      expected = quote(aitchison_distance)
    )
  })
})
