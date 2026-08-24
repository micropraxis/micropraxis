// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

/**
 * RngNormalR -- wraps R::rnorm; the real implementation used in production.
 *
 * The goal is dependency injection: the functions that need random numbers
 * accept an RngNormalPolicy reference rather than calling R::rnorm directly.
 * This struct is the "real" implementation that gets used in production R
 * sessions. For testing, you can swap in RngNormal (a pure C++ RNG) or
 * RngNormalMock (a deterministic sequence) without changing any call-site code.
 *
 * R analogy: this is like defining
 *   rnorm_wrapper <- function(mean, sd) rnorm(1, mean, sd)
 * and then passing it as your rng_fun argument.
 */

#include "micropraxis/rng_normal_policy.h"
#include <Rcpp.h>

/**
 * RngNormalR: wraps R::rnorm; the real implementation used in production.
 *
 * `: public RngNormalPolicy` = "RngNormalR fulfills the RngNormalPolicy
 * contract." Any code that accepts an RngNormalPolicy reference will accept an
 * RngNormalR without modification -- that's the whole point of the policy
 * interface.
 */
struct RngNormalR : public RngNormalPolicy {

  /**
   * Draw one sample from normal with given parameters via R's own RNG.
   *
   * Delegates directly to R::rnorm, so this respects R's current RNG state
   * (set.seed, RNGkind, etc.) exactly as if you had called rnorm() from R.
   *
   * `override` tells the compiler: "I intend this to replace the pure virtual
   * method in RngNormalPolicy." If the signature doesn't match exactly, the
   * compiler errors instead of silently declaring a new unrelated method.
   * Always use override -- it catches typos that would otherwise be silent
   * bugs.
   *
   * `const` after the arguments mirrors the promise in
   * RngNormalPolicy::operator(). R::rnorm internally mutates R's global RNG
   * state, but that happens entirely inside R's runtime -- not through any
   * field of this struct -- so the const promise holds from C++'s perspective.
   */
  double operator()(double mean, double sd) const override {
    return R::rnorm(mean, sd);
  }

  /**
   * No constructor defined.
   *
   * Because RngNormalR holds no data members (it is a pure pass-through to
   * R's RNG) there is nothing to initialize. The compiler generates a default
   * (no-argument) constructor automatically, so you can create one with just
   * RngNormalR{} or RngNormalR().
   *
   * Contrast with RngNormal, which must seed and store an mt19937 engine and a
   * distribution object, or RngMock, which must receive and store its value
   * sequence.
   */
};
