// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

/**
 * RngNormalMock -- deterministic RNG substitute that cycles a fixed sequence;
 * for unit tests.
 */

#pragma once

#include "micropraxis/rng_normal_policy.h"
#include <stdexcept>
#include <vector>

namespace micropraxis {

/**
 * RngNormalMock: cycles a fixed sequence; deterministic, for unit tests.
 *
 * Instead of drawing randomly, this just returns pre-specified values in order,
 * wrapping around if more draws are requested than values given.
 *
 * R analogy: like replacing rnorm with
 *   function(n, ...) rep_len(my_values, n)
 * so your test output is fully reproducible regardless of .Random.seed.
 *
 * `: public RngNormalPolicy` = "RngNormalMock fulfills the RngNormalPolicy
 * contract." Any code that accepts an RngNormalPolicy reference will accept an
 * RngNormalMock without modification. (That's the whole point of the policy
 * interface.)
 */
struct RngNormalMock : public RngNormalPolicy {

  /**
   * The fixed sequence of values to cycle through.
   *
   * Each call to operator() pulls the next value in this vector, wrapping
   * back to the front once the end is reached. R analogy: basically a
   * pre-filled vector that stands in for rnorm's output: fully determined at
   * construction time, so tests are reproducible without touching set.seed.
   */
  std::vector<double> values;

  /**
   * Current position in the sequence.
   *
   * `mutable` is the escape hatch from `const`. Our operator() promises not to
   * modify the object (const), but advancing idx is essentially like advancing
   * an RNG state. `mutable` says: "this field is exempt from the const
   * promise; it may change even in a const method."
   *
   * R analogy: like .Random.seed in R's global env. It changes on every draw
   * even though conceptually you're just "reading" a value.
   *
   * `= 0` is an inline default: since the constructor below doesn't mention
   * idx in its initializer list, this default applies and idx starts at zero.
   */
  mutable std::size_t idx = 0;

  /**
   * Constructor. Accepts the sequence of values to cycle through.
   *
   * `explicit` prevents C++ from using this constructor for implicit type
   * conversions (a common source of subtle bugs).
   *
   * `std::vector<double> vals` is taken *by value*: the caller either copies
   * or moves their data into `vals` at the call site.
   * `: values(std::move(vals))` then *moves* that local copy into our member,
   * transferring the heap buffer ownership with no redundant copy.
   *
   * R analogy: there's no real equivalent.  R always copies on modify. In C++
   * this pattern (take by value, then move into member) is the idiomatic way
   * to accept ownership of data without a redundant copy.
   */
  explicit RngNormalMock(std::vector<double> vals) : values(std::move(vals)) {}

  /**
   * Return the next value in the sequence, ignoring mean and sd.
   *
   * The mean and sd arguments are intentionally ignored. This mock's purpose
   * is reproducibility, not statistical correctness. Callers that need the
   * values to honor a specific mean and sd should compute them explicitly when
   * constructing the value sequence.
   *
   * `override` tells the compiler: "I intend this to replace the pure virtual
   * method in RngNormalPolicy." If the signature doesn't match exactly, the
   * compiler errors instead of silently declaring a new unrelated method.
   * (Prefer using override: it catches typos that would otherwise be silent
   * bugs.)
   *
   * `const` after the arguments mirrors the promise in
   * RngNormalPolicy::operator(). Even though idx is mutated on every call,
   * that's permitted because idx is declared `mutable`: the const promise
   * applies to the rest of the object.
   *
   * % = modulo: wraps the index so we cycle rather than going out of bounds.
   *
   * Throws std::runtime_error if the values vector is empty.
   */
  double operator()(double mean, double sd) const override {
    if (values.empty()) {
      // TODO: throw a micropraxis error instead
      throw std::runtime_error("RngNormalMock: no values provided");
    }

    double v = values[idx % values.size()];
    ++idx;
    return v;
  }
};

} // namespace micropraxis
