# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("variable_count getters", {
  nsamples <- 4
  nfeatures <- 5
  nvariables <- 1

  x <- micropraxis(
    counts = matrix(
      seq_len(nsamples * nfeatures),
      nrow = nsamples,
      ncol = nfeatures,
      dimnames = list(
        paste0("sample_", seq_len(nsamples)),
        paste0("feature_", seq_len(nfeatures))
      )
    ),
    sample_data = data.frame(
      group = rep(c("A", "B"), each = nsamples / 2),
      row.names = paste0("sample_", seq_len(nsamples))
    )
  )

  it("works for micropraxis_mpd objects", {
    expect_equal(variable_count(x), nvariables)
  })

  it("works for dirichlet_community_estimates objects", {
    y <- dirichlet_community_estimates(x, replicates = 2, pseudocount = 1)

    expect_equal(variable_count(y), nvariables)
  })

  it("works for divnet_community_estimates objects", {
    y <- suppressMessages(divnet_community_estimates(
      x,
      formula = ~group,
      base_taxa_index = 1,
      em_iterations = 4,
      em_burn = 2,
      mc_iterations = 50,
      mc_burn = 25,
      step_size = 0.01,
      zero_replacement_value = 0.5,
      bootstrap_replicates = 2
    ))

    expect_equal(variable_count(y), nvariables)
  })

  it("gives the correct error when called on an object for which it isn't defined", {
    expect_error(variable_count(123), class = "micropraxis_dispatch_error")
  })
})
