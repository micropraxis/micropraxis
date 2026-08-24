// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

/**
 * LogContext: a plain key/value bag attached to a log message.
 *
 * Mirrors the `context` argument of `new_micropraxis_message()` in
 * R/conditions.R, but core/ has no dependency on R or Rcpp, so it can't carry
 * an arbitrary R object. Instead, callers stringify whatever they want logged
 * (e.g. `{"em_index", std::to_string(em_index)}`) and each Logger
 * implementation decides what to do with the pairs (print them, record them,
 * or forward them to R as a named character vector).
 */

#pragma once

#include <string>
#include <utility>
#include <vector>

namespace micropraxis {

using LogContext = std::vector<std::pair<std::string, std::string>>;

} // namespace micropraxis
