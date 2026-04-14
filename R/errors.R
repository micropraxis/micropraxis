# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Error constructors ---------------------------------------------------------

# Assertion errors are more like when user provides a formula with variables
# that aren't in the data.
new_assertion_error <- function(message, call = NULL) {
  structure(
    class = c("assertion_error", "microverse_error", "error", "condition"),
    list(message = message, call = call)
  )
}

# State errors are more like when user tries to run Aitchison distance on
# non-CLR transformed data, that sort of thing.
new_state_error <- function(message, current, expected, call = NULL) {
  structure(
    class = c("state_error", "microverse_error", "error", "condition"),
    list(message = message, current = current, expected = expected, call = call)
  )
}

new_internal_error <- function(message, context = NULL, call = NULL) {
  structure(
    class = c("internal_error", "microverse_error", "error", "condition"),
    list(message = message, context = context, call = call)
  )
}

# stop_* wrappers ------------------------------------------------------------

stop_assertion <- function(message, call = NULL) {
  stop(new_assertion_error(message, call = call))
}

# current and expected are character vectors describing the state field(s)
# that failed. Each assert_* function builds the human-readable message
# itself; current/expected are carried as structured fields for programmatic
# inspection.
stop_state <- function(message, current, expected, call = NULL) {
  stop(new_state_error(
    message,
    current = current,
    expected = expected,
    call = call
  ))
}

stop_internal <- function(message, context = NULL, call = NULL) {
  stop(new_internal_error(message, context = context, call = call))
}
