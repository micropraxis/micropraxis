// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

/**
 * RngUniformR -- wraps R::runif; the real implementation used in production.
 *
 * The goal is dependency injection: the functions that need random numbers
 * accept an RngUniformPolicy reference rather than calling R::runif directly.
 * This struct is the "real" implementation that gets used in production R
 * sessions. For testing, you can swap in RngUniform (a pure C++ RNG) or
 * RngUniformMock (a deterministic sequence) without changing any call-site
 * code.
 *
 * R analogy: this is like defining
 *   runif_wrapper <- function(min, max) runif(1, min, max)
 * and then passing it as your rng_fun argument.
 */

#pragma once

#include "micropraxis/rng_uniform_policy.h"
#include <Rcpp.h>

/**
 * RngUniformR: wraps R::runif; the real implementation used in production.
 *
 * `: public RngUniformPolicy` = "RngUniformR fulfills the RngUniformPolicy
 * contract." Any code that accepts an RngUniformPolicy reference will accept an
 * RngUniformR without modification -- that's the whole point of the policy
 * interface.
 */
struct RngUniformR : public RngUniformPolicy {

  /**
   * Draw one sample from uniform over [min, max] via R's own RNG.
   *
   * Delegates directly to R::runif, so this respects R's current RNG state
   * (set.seed, RNGkind, etc.) exactly as if you had called runif() from R.
   *
   * `override` tells the compiler: "I intend this to replace the pure virtual
   * method in RngUniformPolicy." If the signature doesn't match exactly, the
   * compiler errors instead of silently declaring a new unrelated method.
   * Always use override -- it catches typos that would otherwise be silent
   * bugs.
   *
   * `const` after the arguments mirrors the promise in
   * RngUniformPolicy::operator(). R::runif internally mutates R's global RNG
   * state, but that happens entirely inside R's runtime -- not through any
   * field of this struct -- so the const promise holds from C++'s perspective.
   */
  double operator()(double min, double max) const override {
    return R::runif(min, max);
  }

  /**
   * No constructor defined.
   *
   * Because RngUniformR holds no data members (it is a pure pass-through to
   * R's RNG) there is nothing to initialize. The compiler generates a default
   * (no-argument) constructor automatically, so you can create one with just
   * RngUniformR{} or RngUniformR().
   *
   * Contrast with RngUniform, which must seed and store an mt19937 engine and
   * a distribution object, or RngUniformMock, which must receive and store its
   * value sequence.
   */
};
