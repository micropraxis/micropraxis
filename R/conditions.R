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
#' The class names are part of the package's API; handle conditions by class.
#' Every condition has the standard `message` and `call` fields, and some carry
#' extra fields with details of the problem. All of these fields describe the
#' problem for a reader, not for code, and may change in any release, so don't
#' parse or depend on them.
#'
#' @section Errors:
#' Every micropraxis error inherits from `micropraxis_error`, then `error` and
#' `condition`. Catch `micropraxis_error` to handle all of them. The classes
#' below don't inherit from each other, so each error has exactly one of them.
#' In particular, a dataset in the wrong state or an object of the wrong class
#' is a state or dispatch error, not an argument error.
#'
#' - `micropraxis_argument_error`: an argument is invalid. It breaks a
#'   documented requirement that is checked before any computation, for
#'   example a formula naming variables that aren't in the sample data, or a
#'   count table with negative values.
#' - `micropraxis_data_error`: the arguments are valid, but the method cannot
#'   produce a result for these particular data, which only shows once the
#'   computation runs. For example, [pca()] on data with zero total variance,
#'   or a mixed-effects model in [linda()] that fails to converge for a
#'   feature. The remedy is to reconsider the data or the model, not the call.
#' - `micropraxis_state_error`: the data is in the wrong state for the
#'   operation, for example Aitchison distance on data that isn't CLR
#'   transformed.
#' - `micropraxis_version_error`: the object was created by a different major
#'   version of micropraxis than the one installed, so it can't be used.
#' - `micropraxis_dispatch_error`: a generic was called on an object it has no
#'   method for.
#' - `micropraxis_internal_error`: an internal check failed. This is a bug in
#'   micropraxis, so please report it.
#'
#' @section Warnings and messages:
#' - `micropraxis_warning` inherits from `warning` and `condition`.
#' - `micropraxis_message` inherits from `message` and `condition`.
#'   Messages shown when the package is attached also inherit from
#'   `packageStartupMessage`, between `micropraxis_message` and `message`, so
#'   [suppressPackageStartupMessages()] silences them.
#'
#' Conditions don't inherit from `micropraxis`, which is reserved for the
#' package's data and result objects (see [micropraxis_classes]). So
#' `inherits(x, "micropraxis")` is `FALSE` for a caught condition.
#'
#' @examples
#' tryCatch(
#'   shannon(1:3, log_base = 2),
#'   micropraxis_dispatch_error = function(e) "shannon() needs a dataset"
#' )
#'
#' @name micropraxis_conditions
#' @aliases micropraxis_error
#' @aliases micropraxis_argument_error
#' @aliases micropraxis_data_error
#' @aliases micropraxis_state_error
#' @aliases micropraxis_version_error
#' @aliases micropraxis_dispatch_error
#' @aliases micropraxis_internal_error
#' @aliases micropraxis_warning
#' @aliases micropraxis_message
#' @keywords classes
NULL

# Error constructors ---------------------------------------------------------

# Argument errors are more like when user provides a formula with variables
# that aren't in the data.
new_argument_error <- function(message, call = NULL) {
  structure(
    class = c(
      "micropraxis_argument_error",
      "micropraxis_error",
      "error",
      "condition"
    ),
    list(message = message, call = call)
  )
}

# Data errors are when every argument is valid, but the method cannot produce a
# result for these particular values, which is only found out by running the
# computation (a model that does not converge, zero total variance). Anything
# a check of the arguments could catch up front is an argument error instead.
new_data_error <- function(message, call = NULL) {
  structure(
    class = c(
      "micropraxis_data_error",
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

# Version errors are when an object was created by a different major version
# of micropraxis than the one running. As with state errors, the caller builds
# the message; object_version and current_version are the two major versions,
# carried as integers for programmatic inspection.
new_version_error <- function(
  message,
  object_version,
  current_version,
  call = NULL
) {
  structure(
    class = c(
      "micropraxis_version_error",
      "micropraxis_error",
      "error",
      "condition"
    ),
    list(
      message = message,
      object_version = object_version,
      current_version = current_version,
      call = call
    )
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

# stop_* wrappers ------------------------------------------------------------

stop_argument <- function(message, call = NULL) {
  stop(new_argument_error(message, call = call))
}

stop_data <- function(message, call = NULL) {
  stop(new_data_error(message, call = call))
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

stop_version <- function(
  message,
  object_version,
  current_version,
  call = NULL
) {
  stop(new_version_error(
    message,
    object_version = object_version,
    current_version = current_version,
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

# message() prints a condition object's text as is, without the newline it
# appends to plain strings, so the newline is added here, matching the
# conditionMessage() of base R's own message conditions.
new_micropraxis_message <- function(message, context = NULL, call = NULL) {
  structure(
    class = c("micropraxis_message", "message", "condition"),
    list(message = paste0(message, "\n"), context = context, call = call)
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

# For .onAttach(). The packageStartupMessage class is what
# suppressPackageStartupMessages() muffles; base R's packageStartupMessage()
# can't be used because it would drop the micropraxis_message class.
startup_message_micropraxis <- function(message) {
  condition <- new_micropraxis_message(message = message)
  class(condition) <- c(
    "micropraxis_message",
    "packageStartupMessage",
    "message",
    "condition"
  )
  message(condition)
}

# Helpers --------------------------------------------------------------------

# Returns the name of the called function, e.g. "clr" for `clr(x, log_base = 2)`,
# so that messages can name the function the user called ("cannot apply
# 'clr': ...").
called_function_name <- function(call) {
  deparse1(call[[1]])
}
