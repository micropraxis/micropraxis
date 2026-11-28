# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Nested, stack-based timer used by the vignettes to report how long chunks
# take. Not exported: it is a convenience for the vignettes, not part of the
# API, so vignettes call it as `micropraxis:::new_timer()`.
#
# Returns a list of two closures sharing one stack:
#   - `start(label = "Elapsed time")` pushes the current time and a label.
#   - `stop()` pops the most recent `start()`, prints the elapsed seconds and
#     its label, and invisibly returns the `proc.time()` difference. Calls
#     nest, so each `stop()` matches the latest unmatched `start()`. With an
#     empty stack it emits a message and invisibly returns NULL.
new_timer <- function() {
  time_stack <- list()

  start <- function(label = "Elapsed time") {
    item <- list(time = proc.time(), label = label)
    time_stack[[length(time_stack) + 1]] <<- item
    invisible(time_stack)
  }

  stop <- function() {
    n <- length(time_stack)
    if (n == 0) {
      message("Timer stack is empty. Call $start() first.")
      return(invisible(NULL))
    }

    # Grab the top item and remove it from the stack
    current_item <- time_stack[[n]]
    time_stack[[n]] <<- NULL

    elapsed <- proc.time() - current_item$time
    cat(sprintf(
      "ELAPSED TIME %.3f sec | %s\n",
      elapsed[3],
      current_item$label
    ))
    invisible(elapsed)
  }

  list(start = start, stop = stop)
}
