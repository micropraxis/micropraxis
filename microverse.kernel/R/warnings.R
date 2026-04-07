# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

# Warning constructors -------------------------------------------------------

new_microverse_warning <- function(message, context = NULL, call = NULL) {
  structure(
    class = c("microverse_warning", "warning", "condition"),
    list(message = message, context = context, call = call)
  )
}

# warn_* wrappers ------------------------------------------------------------

warn_microverse <- function(message, context = NULL, call = NULL) {
  warning(new_microverse_warning(
    message = message,
    context = context,
    call = call
  ))
}
