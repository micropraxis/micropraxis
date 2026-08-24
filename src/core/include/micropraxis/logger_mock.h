// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

/**
 * LoggerMock: records calls instead of emitting them; for unit tests.
 */

#pragma once

#include "micropraxis/log_context.h"
#include <string>
#include <utility>
#include <vector>

namespace micropraxis {

/**
 * LoggerMock: records every call instead of emitting it; for unit tests.
 *
 * Tests can inspect `calls` afterwards to assert that a particular message
 * (and/or context) was logged, without needing an R session or stderr
 * capture.
 *
 */
struct LoggerMock {

  /**
   * `mutable` for the same reason as the Rng*Mock structs: operator()
   * promises not to modify the object (const), but recording a call
   * necessarily appends to `calls`. The const promise applies to the rest of
   * the object; `calls` is explicitly exempted.
   */
  mutable std::vector<std::pair<std::string, LogContext>> calls;

  void operator()(const std::string &message,
                  const LogContext &context = {}) const {
    calls.emplace_back(message, context);
  }
};

} // namespace micropraxis
