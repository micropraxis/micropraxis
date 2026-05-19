# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `alpha2` object constructor. Does no validation.
new_alpha2 <- function(
  values,
  variances,
  method,
  mpd,
  community_estimates,
  provenance
) {
  structure(
    list(
      values = values,
      variances = variances,
      method = method,
      community_estimates = community_estimates,
      provenance = provenance
    ),
    class = c("micropraxis_alpha2", "micropraxis")
  )
}

# Shared invariant checks for alpha2 objects. stop_fn controls which error
# class is thrown: stop_assertion (user context) or stop_internal (audit).
#
# This indirection is so we can show better error messages to users depending on
# context in which the error occurs.
check_alpha2_fields <- function(x, stop_fn) {
  values <- x$values
  variances <- x$variances
  method <- x$method
  community_estimates <- x$community_estimates
  provenance <- x$provenance

  # Type checks --------------------------------------------------------------

  if (!is.numeric(values)) {
    stop_fn("values must be a numeric vector")
  }

  if (!is.numeric(variances)) {
    stop_fn("variances must be a numeric vector")
  }

  if (!is.character(method) || length(method) != 1 || is.na(method)) {
    stop_fn("method must be a single non-NA character string")
  }

  if (!inherits(community_estimates, "micropraxis_community_estimates")) {
    stop_fn(
      "community_estimates must be an micropraxis_community_estimates object"
    )
  }

  if (!is.list(provenance)) {
    stop_fn("provenance must be a list")
  }

  # Structure checks ---------------------------------------------------------

  if (length(values) == 0) {
    stop_fn("values must be non-empty")
  }

  if (length(variances) == 0) {
    stop_fn("variances must be non-empty")
  }

  if (is.null(names(values))) {
    stop_fn("values must be a named vector")
  }

  if (is.null(names(variances))) {
    stop_fn("variances must be a named vector")
  }

  # Cross-field consistency checks -------------------------------------------

  # TODO: does the community_estimates type need sample_ids too?
  # if (!identical(names(values), mpd$sample_ids)) {
  #   stop_fn("names(values) must be identical to mpd$sample_ids")
  # }

  if (length(values) != length(variances)) {
    stop_fn("values and variances must have the same length")
  }

  if (!identical(names(values), names(variances))) {
    stop_fn("names(values) must be identical to names(variances)")
  }

  x
}

# Called when constructing an alpha2 object from user-supplied inputs.
# Throws assertion_error on failure.
validate_alpha2 <- function(x) {
  check_alpha2_fields(x, stop_fn = stop_assertion)
}

# Called at the end of alpha2-producing functions (e.g. shannon) to verify
# the package produced a well-formed object. Throws internal_error on failure.
audit_alpha2 <- function(x) {
  check_alpha2_fields(x, stop_fn = stop_internal)
}


#' Plot micropraxis alpha 2 objects
#'
#' @param x A micropraxis alpha 2 object.
#' @param ... Additional arguments (ignored).
#'
#' @export
#'
plot.micropraxis_alpha2 <- function(x, ...) {
  base_color <- "#444444"

  old_par <- graphics::par(
    mgp = c(1.5, 0.4, 0),
    tcl = -0.25,
    ## Shrink the tick labels.
    cex.axis = 0.85,
    ## Set the axis label color
    col.lab = base_color,
    ## Adjust the margin:  bottom, left, top, right
    mar = c(3, 3, 1, 3.5)
  )

  on.exit(graphics::par(old_par), add = TRUE)

  sample_ids <- names(x$values)
  y_values <- x$values
  x_values <- seq_along(y_values) |> `names<-`(sample_ids)
  ymin <- y_values - 2 * sqrt(x$variances)
  ymax <- y_values + 2 * sqrt(x$variances)

  graphics::plot(
    # TODO: x label names
    x = x_values,
    y = y_values,
    bty = "n",
    xaxt = "n",
    yaxt = "n",
    pch = 20,
    cex = 1.4,
    ylim = c(min(0, y_values, ymin, ymax), max(y_values, ymin, ymax)),
    xlab = "Sample",
    ylab = "Shannon Index"
  )

  graphics::box(
    "plot",
    bty = "l",
    lwd = 2,
    ## Set the box color.
    col = base_color
  )

  graphics::axis(
    side = 1,
    at = x_values,
    labels = sample_ids,
    lwd = 0,
    lwd.ticks = 2,
    mgp = c(1.5, 0.2, 0),
    ## Set the axis tick and tick label colors.
    col = base_color,
    col.axis = base_color
  )

  graphics::axis(
    side = 2,
    lwd = 0,
    lwd.ticks = 2,
    las = 2,
    ## Set the axis tick and tick label colors.
    col = base_color,
    col.axis = base_color
  )

  graphics::segments(
    x0 = x_values,
    y0 = ymin,
    x1 = x_values,
    y1 = ymax,
    lwd = 2
  )
}
