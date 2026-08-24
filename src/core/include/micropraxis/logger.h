// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

/**
 * Logger: writes to stderr; use in pure C++ tests outside of R.
 */

#pragma once

#include "micropraxis/log_context.h"
#include <iostream>

namespace micropraxis {

/**
 * Logger: writes to stderr; use in pure C++ tests outside of R.
 *
 * Unlike the Rng* structs, there is no LoggerPolicy base class here. Every
 * consumer of a logger (fit_aitchison, proportionality, etc.) accepts it as a
 * template parameter rather than through a pointer/reference to a common
 * base, so there's no dynamic dispatch to support. Instead, duck typing is all
 * that's needed. Any type with a matching `operator()(message, context)` can
 * stand in.
 *
 */
struct Logger {

  /**
   * Write a message (and optional context pairs) to stderr.
   *
   * `context` defaults to empty so call sites that have nothing structured to
   * report can just write `log("some message")`.
   */
  void operator()(const std::string &message,
                  const LogContext &context = {}) const {
    std::cerr << message;
    for (const auto &[key, value] : context) {
      std::cerr << " " << key << "=" << value;
    }
    std::cerr << "\n";
  }
};

} // namespace micropraxis
