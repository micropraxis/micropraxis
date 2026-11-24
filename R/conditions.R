# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Conditions signalled by micropraxis
#'
#' @description
#' micropraxis signals its errors, warnings and messages as classed
#' conditions. Catch them by class with [tryCatch()] or
#' [withCallingHandlers()], or test for them with the `class` argument of
#' `testthat::expect_error()` and its relatives.
#'
#' The class names and the fields listed here are part of the package's API.
#' Every condition also has the standard `message` and `call` fields.
#'
#' @section Errors:
#' Every micropraxis error inherits from `micropraxis_error`, then `error` and
#' `condition`. Catch `micropraxis_error` to handle all of them.
#'
#' - `micropraxis_assertion_error`: an argument is invalid, for example a
#'   formula naming variables that aren't in the sample data.
#' - `micropraxis_state_error`: the data is in the wrong state for the
#'   operation, for example Aitchison distance on data that isn't CLR
#'   transformed. Extra fields: `current` and `expected`, character vectors
#'   describing the state that was found and the state the operation needs.
#' - `micropraxis_dispatch_error`: a generic was called on an object it has no
#'   method for. Extra fields: `generic`, the generic's name, and
#'   `actual_class`, the class vector of the object passed.
#' - `micropraxis_internal_error`: an internal check failed. This is a bug in
#'   micropraxis, so please report it. Extra field: `context`, a list with
#'   details, or `NULL`.
#'
#' @section Warnings and messages:
#' - `micropraxis_warning` inherits from `warning` and `condition`. Extra
#'   field: `context`, a list with details, or `NULL`.
#' - `micropraxis_message` inherits from `message` and `condition`. Extra
#'   field: `context`, a list with details, or `NULL`.
#'
#' Conditions don't inherit from `micropraxis`, which is reserved for the
#' package's data and result objects (see [micropraxis_classes]). So
#' `inherits(x, "micropraxis")` is `FALSE` for a caught condition.
#'
#' @examples
#' tryCatch(
#'   shannon(1:3, base = 2),
#'   micropraxis_dispatch_error = function(e) e$actual_class
#' )
#'
#' @name micropraxis_conditions
#' @aliases micropraxis_error micropraxis_assertion_error
#'   micropraxis_state_error micropraxis_dispatch_error
#'   micropraxis_internal_error micropraxis_warning micropraxis_message
#' @keywords classes
NULL

# Error constructors ---------------------------------------------------------

# Assertion errors are more like when user provides a formula with variables
# that aren't in the data.
new_assertion_error <- function(message, call = NULL) {
  structure(
    class = c(
      "micropraxis_assertion_error",
      "micropraxis_error",
      "error",
      "condition"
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
      "condition"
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
      "condition"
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
      "condition"
    ),
    list(
      message = message,
      generic = generic,
      actual_class = actual_class,
      call = call
    )
  )
}

#' Test whether an object is a micropraxis assertion error.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_assertion_error <- function(x) inherits(x, "micropraxis_assertion_error")

#' Test whether an object is a micropraxis state error.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_state_error <- function(x) inherits(x, "micropraxis_state_error")

#' Test whether an object is a micropraxis internal error.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_internal_error <- function(x) inherits(x, "micropraxis_internal_error")

#' Test whether an object is a micropraxis dispatch error.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_dispatch_error <- function(x) inherits(x, "micropraxis_dispatch_error")

#' Test whether an object is a micropraxis error.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_micropraxis_error <- function(x) inherits(x, "micropraxis_error")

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
    class = c("micropraxis_warning", "warning", "condition"),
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
    class = c("micropraxis_message", "message", "condition"),
    list(message = message, context = context, call = call)
  )
}

#' Test whether an object is a micropraxis warning.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_micropraxis_warning <- function(x) inherits(x, "micropraxis_warning")

#' Test whether an object is a micropraxis message.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_micropraxis_message <- function(x) inherits(x, "micropraxis_message")

# message_* wrappers ---------------------------------------------------------

message_micropraxis <- function(message, context = NULL, call = NULL) {
  message(new_micropraxis_message(
    message = message,
    context = context,
    call = call
  ))
}
