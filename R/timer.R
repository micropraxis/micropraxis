# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Nested Stack-Based Timer
#'
#' @return A list of functions: \code{push} and \code{pop}
#'
#' @export
#'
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
