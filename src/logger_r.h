// SPDX-License-Identifier: GPL-3.0
// SPDX-FileCopyrightText: 2026 micropraxis authors

/**
 * LoggerR -- forwards to R's message_micropraxis(); the real implementation
 * used in production.
 *
 * The goal is dependency injection: the functions that need to log accept a
 * logger as a template parameter rather than calling into R directly. This
 * struct is the "real" implementation used in production R sessions. For
 * pure C++ tests, swap in micropraxis::Logger (writes to stderr) or
 * micropraxis::LoggerMock (records calls) without changing any call-site
 * code.
 *
 * Routing through message_micropraxis() (see R/conditions.R) means messages
 * originating in C++ come out shaped identically to ones raised directly from
 * R: same condition classes (micropraxis_message, message, condition,
 * micropraxis).
 */

#pragma once

#include "micropraxis/log_context.h"
#include <Rcpp.h>

/**
 * LoggerR: forwards to R's message_micropraxis(); the real implementation
 * used in production.
 *
 * message_micropraxis() is not exported from the package namespace, but
 * Rcpp::Environment::namespace_env() gives access to the full namespace
 * environment (exported or not), so this works the same whether or not the
 * function is ever added to NAMESPACE.
 */
struct LoggerR {

  /**
   * Forward a message (and optional context pairs) to message_micropraxis().
   *
   * `context` is converted to a named character vector, matching what an R
   * caller would typically pass as the `context` argument. An empty context
   * is forwarded as NULL, matching message_micropraxis()'s default.
   */
  void operator()(const std::string &message,
                  const micropraxis::LogContext &context = {}) const {
    Rcpp::Function message_micropraxis(
        "message_micropraxis", Rcpp::Environment::namespace_env("micropraxis"));

    if (context.empty()) {
      message_micropraxis(message);
      return;
    }

    Rcpp::CharacterVector values(context.size());
    Rcpp::CharacterVector names(context.size());
    for (std::size_t i = 0; i < context.size(); ++i) {
      names[i] = context[i].first;
      values[i] = context[i].second;
    }
    values.attr("names") = names;

    message_micropraxis(message, Rcpp::Named("context") = values);
  }
};
