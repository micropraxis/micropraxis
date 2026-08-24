# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# This is adapted from ALDEx3 -- MIT License Copyright (c) 2026 ALDEx3 authors

rdirichlet <- function(n, alpha) {
  D <- length(alpha)

  # Sample from Gamma(alpha[d], 1) for each component d, on the log scale.
  # Working in log space avoids underflow when alpha values are small.
  # out: D x n
  out <- matrix(NA, D, n)
  for (d in seq_len(D)) {
    out[d, ] <- log(stats::rgamma(n, alpha[d], 1))
  }

  # To normalize each column to sum to 1 (on the probability scale), we need
  # to subtract log(sum(exp(out))) from each column. Computing sum(exp(out))
  # directly risks overflow/underflow, so we use the log-sum-exp trick:
  # log(sum(exp(x))) = m + log(sum(exp(x - m))), where m = max(x).
  # Subtracting the column maximum before exponentiating keeps values in a
  # safe range, and adding it back gives the correct result.

  # col_max: length n (one max per column/sample)
  col_max <- apply(out, 2, max)

  # Subtract column maxima, exponentiate, sum, log, then add maxima back.
  # log_norm: length n (one log-normalizing-constant per column/sample)
  log_norm <- log(colSums(exp(sweep(out, 2, col_max, FUN = "-")))) + col_max

  # Subtract the log-normalizing-constant from each column and exponentiate
  # to recover normalized probabilities. Each column now sums to 1.
  # res: D x n
  exp(sweep(out, 2, log_norm, FUN = "-"))
}
