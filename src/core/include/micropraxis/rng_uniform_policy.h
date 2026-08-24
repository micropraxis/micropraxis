// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

/**
 * "RNG uniform policy" -- A swappable interface for drawing from uniform
 * distributions.
 *
 * The goal is dependency injection: the functions that need random numbers
 * accept an RngUniformPolicy object rather than calling R::runif directly, so
 * we can swap in a C++ RNG or a deterministic mock for testing.
 *
 * R analogy: basically like passing an `rng_fun = runif` argument to a
 * function, where callers can substitute their own function. Except here the
 * "function" is a C++ object that behaves like a function when you call it.
 */

#pragma once

/**
 * Abstract base struct for uniform RNG policies.
 *
 * This is an *abstract base struct*. It defines what any RngUniformPolicy
 * object must be able to do, but provides no implementation itself. You cannot
 * create an RngUniformPolicy directly; you can only use it through a concrete
 * subtype.
 *
 * R analogy: imagine writing a function that accepts any callable `f` where
 * you expect f(min, max) -> double. This struct is the formal declaration of
 * that contract. In R you'd just document it; in C++ you enforce it.
 */
struct RngUniformPolicy {

  /**
   * Draw one sample from a uniform dist over [min, max].
   *
   * operator() is what makes an object *callable*, i.e., you can write
   * rng(0.0, 1.0) and it dispatches to this method. C++ calls objects that do
   * this "functors". R analogy: it's what lets you treat an object like a
   * function, similar to how a closure in R is also an object.
   *
   * `= 0` means "pure virtual": no implementation here, must be provided by
   * each concrete subtype. Failing to implement it is a compile error.
   *
   * `const` after the arguments means: calling this does not modify the object
   * itself.
   */
  virtual double operator()(double min, double max) const = 0;

  /**
   * Virtual destructor.
   *
   * Required boilerplate whenever you use inheritance in C++. Without this,
   * deleting something through an RngUniformPolicy pointer would only run
   * RngUniformPolicy's cleanup, leaking the actual object's resources. `=
   * default` means: "compiler, generate the obvious do-nothing body."
   */
  virtual ~RngUniformPolicy() = default;
};
