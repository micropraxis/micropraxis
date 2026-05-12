# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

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
