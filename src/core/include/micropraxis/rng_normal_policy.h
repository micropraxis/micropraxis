// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

/**
 * "RNG normal policy" -- A swappable interface for drawing from normal
 * distributions.
 *
 * The goal is dependency injection: the functions that need random numbers
 * accept an RngNormalPolicy object rather than calling R::rnorm directly, so
 * we can swap in a C++ RNG or a deterministic mock for testing.
 *
 * R analogy: basically like passing an `rng_fun = rnorm` argument to a
 * function, where callers can substitute their own function. Except here the
 * "function" is a C++ object that behaves like a function when you call it.
 */

#pragma once

/**
 * Abstract base struct for normal RNG policies.
 *
 * This is an *abstract base struct*. It defines what any RngNormalPolicy
 * object must be able to do, but provides no implementation itself. You cannot
 * create an RngNormalPolicy directly; you can only use it through a concrete
 * subtype.
 *
 * R analogy: imagine writing a function that accepts any callable `f` where
 * you expect f(mean, sd) -> double. This struct is the formal declaration of
 * that contract. In R you'd just document it; in C++ you enforce it.
 */
struct RngNormalPolicy {

  /**
   * Draw one sample from a normal dist with given mean and sd.
   *
   * operator() is what makes an object *callable*, i.e., you can write
   * rng(0.0, sd) and it dispatches to this method. C++ calls objects that do
   * this "functors". R analogy: it's what lets you treat an object like a
   * function, similar to how a closure in R is also an object.
   *
   * `= 0` means "pure virtual": no implementation here, must be provided by
   * each concrete subtype. Failing to implement it is a compile error.
   *
   * `const` after the arguments means: calling this does not modify the object
   * itself.
   */
  virtual double operator()(double mean, double sd) const = 0;

  /**
   * Virtual destructor.
   *
   * Required boilerplate whenever you use inheritance in C++. Without this,
   * deleting something through an RngNormalPolicy pointer would only run
   * RngNormalPolicy's cleanup, leaking the actual object's resources. `=
   * default` means: "compiler, generate the obvious do-nothing body."
   */
  virtual ~RngNormalPolicy() = default;
};
