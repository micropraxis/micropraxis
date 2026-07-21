# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Error constructors ---------------------------------------------------------

# Assertion errors are more like when user provides a formula with variables
# that aren't in the data.
new_assertion_error <- function(message, call = NULL) {
  structure(
    class = c(
      "micropraxis_assertion_error",
      "micropraxis_error",
      "error",
      "condition",
      "micropraxis"
    ),
    list(message = message, call = call)
  )
}

# State errors are more like when user tries to run Aitchison distance on
# non-CLR transformed data, that sort of thing.
new_state_error <- function(message, current, expected, call = NULL) {
  structure(
    class = c(
      "micropraxis_state_error",
      "micropraxis_error",
      "error",
      "condition",
      "micropraxis"
    ),
    list(message = message, current = current, expected = expected, call = call)
  )
}

new_internal_error <- function(message, context = NULL, call = NULL) {
  structure(
    class = c(
      "micropraxis_internal_error",
      "micropraxis_error",
      "error",
      "condition",
      "micropraxis"
    ),
    list(message = message, context = context, call = call)
  )
}

new_dispatch_error <- function(message, generic, actual_class, call = NULL) {
  structure(
    class = c(
      "micropraxis_dispatch_error",
      "micropraxis_error",
      "error",
      "condition",
      "micropraxis"
    ),
    list(
      message = message,
      generic = generic,
      actual_class = actual_class,
      call = call
    )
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

stop_dispatch <- function(generic, actual_class, call = NULL) {
  stop(new_dispatch_error(
    message = sprintf(
      "`%s()` is not defined for objects of class \"%s\".",
      generic,
      paste(actual_class, collapse = ", ")
    ),
    generic = generic,
    actual_class = actual_class,
    call = call
  ))
}

# Warning constructors -------------------------------------------------------

new_micropraxis_warning <- function(message, context = NULL, call = NULL) {
  structure(
    class = c("micropraxis_warning", "warning", "condition", "micropraxis"),
    list(message = message, context = context, call = call)
  )
}

# warn_* wrappers ------------------------------------------------------------

warn_micropraxis <- function(message, context = NULL, call = NULL) {
  warning(new_micropraxis_warning(
    message = message,
    context = context,
    call = call
  ))
}

# Message constructors -------------------------------------------------------

new_micropraxis_message <- function(message, context = NULL, call = NULL) {
  structure(
    class = c("micropraxis_message", "message", "condition", "micropraxis"),
    list(message = message, context = context, call = call)
  )
}

# message_* wrappers ---------------------------------------------------------

message_micropraxis <- function(message, context = NULL, call = NULL) {
  message(new_micropraxis_message(
    message = message,
    context = context,
    call = call
  ))
}
