// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

/**
 * RngUniform -- C++ standard-library RNG; useful in pure C++ tests outside of
 * R.
 */

#pragma once

#include "micropraxis/rng_uniform_policy.h"
#include <random>

namespace micropraxis {

/**
 * RngUniform: uses C++'s own RNG; useful in pure C++ tests outside of R.
 *
 * This one holds state: a seeded RNG engine and a distribution object.
 *
 * `: public RngUniformPolicy` = "RngUniform fulfills the RngUniformPolicy
 * contract."
 */
struct RngUniform : public RngUniformPolicy {

  /**
   * Mersenne Twister RNG engine.
   *
   * `mutable` is the escape hatch from `const`. Our operator() promises not to
   * modify the object (const), but drawing a random number *necessarily*
   * advances the RNG state. `mutable` says: "this field is exempt from the
   * const promise -- it may change even in a const method."
   *
   * R analogy: like .Random.seed in R's global env. It changes on every draw
   * even though conceptually you're just "reading" a random number.
   */
  mutable std::mt19937 gen;

  /**
   * Uniform(0, 1) distribution object.
   *
   * Also marked `mutable` for the same reason as `gen`: sampling advances its
   * internal state even in a const context.
   *
   * We use the canonical [0, 1) base distribution and shift/scale in
   * operator() to produce the requested [min, max) range.
   */
  mutable std::uniform_real_distribution<double> dist;

  /**
   * Constructor.
   *
   * `explicit` prevents C++ from using this constructor for implicit type
   * conversions (a common source of bugs).
   *
   * The argument `seed = std::random_device{}()` is a default argument:
   *   - std::random_device{}   creates a temporary hardware-entropy source
   *   - the trailing ()        calls it immediately to get one random uint
   * So if you don't pass a seed, you get a hardware-random one.
   * R analogy: like set.seed() -- omitting it lets R pick one from the OS.
   *
   * `: gen(seed), dist(0.0, 1.0)` is the *member initializer list*. This is
   * how C++ initializes struct fields before the constructor body runs. Always
   * prefer this over assigning inside `{}`. R has no direct equivalent; it's
   * like initializing fields at definition time in a reference class, but
   * guaranteed to run in the right order.
   *
   * The `{}` at the end is an empty constructor body. All the work was done
   * in the initializer list.
   */
  explicit RngUniform(unsigned int seed = std::random_device{}())
      : gen(seed), dist(0.0, 1.0) {}

  /**
   * Draw one sample from a uniform distribution over [min, max).
   *
   * dist(gen) draws one Uniform(0, 1) number using the engine. We manually
   * shift/scale to get Uniform(min, max).
   *
   * R analogy: min + (max - min) * runif(1, 0, 1)
   *
   * `override` tells the compiler: "I intend this to replace the pure virtual
   * method in RngUniformPolicy." If the signature doesn't match exactly, the
   * compiler errors instead of silently declaring a new unrelated method.
   * Always use override -- it catches typos that would otherwise be silent
   * bugs.
   */
  double operator()(double min, double max) const override {
    return min + (max - min) * dist(gen);
  }
};

} // namespace micropraxis
