# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Create an empty provenance record.
new_provenance <- function() {
  new_micropraxis_object(list(), class = "micropraxis_provenance")
}


#' Extract provenance metadata
#'
#' @param x An object from which to extract provenance.
#' @return A `micropraxis_provenance` object (see [micropraxis_classes]): an
#'   unnamed list with one element per step that made `x`, in the order the
#'   steps ran, starting with [micropraxis()]. Each step is a list with these
#'   fields:
#'   \describe{
#'     \item{`step`}{The name of the function that ran the step, a single
#'       string, such as `"clr"`.}
#'     \item{`arguments`}{A named list of the evaluated arguments of the step,
#'       other than the object it was applied to.}
#'     \item{`call`}{The call that ran the step, as an unevaluated call.}
#'     \item{`version`}{The full version of micropraxis that ran the step, a
#'       single string, such as `"1.0.0"`.}
#'   }
#'
#' @export
#'
provenance <- function(x) UseMethod("provenance")

#' @rdname provenance
#' @export
provenance.default <- function(x) {
  stop_dispatch(
    generic = "provenance",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname provenance
#' @export
provenance.micropraxis_dataset <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_provenance", exact = TRUE)
}

#' @rdname provenance
#' @export
provenance.micropraxis_community_estimates <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_provenance", exact = TRUE)
}

#' @rdname provenance
#' @export
provenance.micropraxis_alpha <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_provenance", exact = TRUE)
}

#' @rdname provenance
#' @export
provenance.micropraxis_pca <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_provenance", exact = TRUE)
}

#' @rdname provenance
#' @export
provenance.micropraxis_linda <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_provenance", exact = TRUE)
}


#' @rdname provenance
#' @export
provenance.micropraxis_dissimilarity <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_provenance", exact = TRUE)
}

#' @rdname provenance
#' @export
provenance.micropraxis_quantified_dissimilarity <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_provenance", exact = TRUE)
}

#' @rdname provenance
#' @export
provenance.micropraxis_permanova <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_provenance", exact = TRUE)
}

#' @rdname provenance
#' @export
provenance.micropraxis_permdisp <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_provenance", exact = TRUE)
}

#' @rdname provenance
#' @export
provenance.micropraxis_proportionality <- function(x) {
  check_object_version(x, call = sys.call(-1L))
  attr(x, "micropraxis_provenance", exact = TRUE)
}

# Return a copy of `x` with one step appended to its provenance.
add_step <- function(x, step, arguments, call) UseMethod("add_step")

#' @exportS3Method add_step default
#' @noRd
add_step.default <- function(x, step, arguments, call) {
  stop_dispatch(
    generic = "add_step",
    actual_class = class(x),
    call = call
  )
}

#' @exportS3Method add_step micropraxis_dataset
#' @noRd
add_step.micropraxis_dataset <- function(x, step, arguments, call) {
  check_object_version(x, call = "add_step")
  do_add_step(x, step, arguments, call)
}

#' @exportS3Method add_step micropraxis_divnet_community_estimates
#' @noRd
add_step.micropraxis_divnet_community_estimates <- function(
  x,
  step,
  arguments,
  call
) {
  check_object_version(x, call = "add_step")
  do_add_step(x, step, arguments, call)
}

# Return a copy of `x` with the added step. Doesn't modify x.
do_add_step <- function(x, step, arguments, call) {
  provenance <- attr(x, "micropraxis_provenance", exact = TRUE)

  if (is.null(provenance)) {
    provenance <- new_provenance()
  }

  attr(x, "micropraxis_provenance") <- append_step(
    provenance,
    step = step,
    arguments = arguments,
    call = call
  )

  x
}

# Return a copy of `provenance` with one step appended.
append_step <- function(provenance, step, arguments, call) {
  UseMethod("append_step")
}

#' @exportS3Method append_step default
#' @noRd
append_step.default <- function(provenance, step, arguments, call) {
  stop_dispatch(
    generic = "append_step",
    actual_class = class(provenance),
    call = call
  )
}

#' @exportS3Method append_step micropraxis_provenance
#' @noRd
append_step.micropraxis_provenance <- function(provenance, step, arguments, call) {
  check_object_version(provenance, call = "append_step")
  # Assign in place rather than rebuilding with structure(), which would keep
  # only the class and drop the provenance object's own version stamp.
  #
  # Each step records the full version that ran it. Unlike the object's major
  # version stamp, it is written once and never needs updating, so it shows
  # exactly which version ran each step of a saved object.
  provenance[[length(provenance) + 1L]] <- list(
    step = step,
    arguments = arguments,
    call = call,
    version = micropraxis_version()
  )
  provenance
}


# Build the displayable call for a single provenance step: rename the
# dispatched method to its generic name (recorded in `step`), and, for every
# entry but the first, drop the leading dispatch argument since it is always
# just "whatever came out of the previous step" and isn't informative to show.
# The first call should always be micropraxis, so we show all of its
# arguments.
step_call <- function(entry, first_call) {
  call <- entry$call

  # Replace dispatched method name with generic name.
  # E.g., blah.micropraxis_thing -> blah
  call[[1]] <- as.name(entry$step)

  if (isTRUE(first_call) && entry$step != "micropraxis") {
    stop_internal(
      "first call should always be micropraxis",
      call = quote(print(x))
    )
  }

  if (!first_call) {
    call <- as.call(c(
      # The function name
      call[[1]],
      # All the parts of the call other than the function name, and the
      # first argument to the function, which is always the "main" type
      # being dispatched upon.
      as.list(call)[-(1:2)]
    ))
  }

  call
}

format_argument_compact <- function(x) {
  if (is.null(x)) {
    return("NULL")
  }

  if (is.matrix(x)) {
    return(sprintf("<%d x %d matrix>", nrow(x), ncol(x)))
  }

  if (is.data.frame(x)) {
    return(sprintf("<%d x %d data.frame>", nrow(x), ncol(x)))
  }

  if (inherits(x, "micropraxis")) {
    return(sprintf("<%s>", class(x)[1]))
  }

  if (length(x) == 1) {
    return(deparse(x))
  }

  sprintf("<%s>", class(x)[1])
}

# Render a full (untruncated) deparse of an evaluated argument value. Used by
# argument_style = "full", as opposed to format_arg()'s summarized form.
format_argument_full <- function(x) {
  paste(deparse(x), collapse = "\n")
}

# Render a list of evaluated arguments (entry$arguments) as "name = value, ..."
# text, using `format_fn` to render each individual value. Shared by both the
# pipeline and steps layouts for argument_style %in% c("compact", "full").
format_step_arguments <- function(args, format_fn) {
  if (length(args) == 0) {
    return("")
  }

  values <- vapply(args, format_fn, character(1))
  arg_names <- names(args)

  if (is.null(arg_names)) {
    arg_names <- rep("", length(args))
  }

  paste(
    ifelse(nzchar(arg_names), paste0(arg_names, " = ", values), values),
    collapse = ", "
  )
}

# Render a single provenance entry's arguments as text, according to
# argument_style:
#   "call"    - the original unevaluated call expression (variable names as
#               written, via step_call())
#   "compact" - each evaluated argument summarized with format_arg()
#   "full"    - each evaluated argument fully deparsed, untruncated
# Returns a single string of the form "step_name(args...)".
format_step_entry <- function(entry, first_call, argument_style) {
  if (argument_style == "call") {
    return(deparse1(step_call(entry, first_call)))
  }

  format_fn <- switch(
    argument_style,
    compact = format_argument_compact,
    full = format_argument_full
  )

  sprintf("%s(%s)", entry$step, format_step_arguments(entry$arguments, format_fn))
}

format_provenance <- function(
  x,
  argument_style = c("call", "compact", "full")
) {
  # Not an external function, so we don't bother with real S3 dispatch here.
  if (!inherits(x, "micropraxis_provenance")) {
    stop_internal(
      "x must be a micropraxis_provenance object",
      call = quote(print(x))
    )
  }

  argument_style <- match_choice(
    argument_style,
    choices = c("call", "compact", "full"),
    argument_name = "argument_style",
    call = quote(print(x))
  )

  calls <- Map(
    function(entry, first_call) {
      format_step_entry(entry, first_call, argument_style)
    },
    x,
    # TRUE only for the first element in the list x
    seq_along(x) == 1
  )

  # Print it is a pretty pipeline
  paste(unlist(calls), collapse = " |>\n  ")
}

# Render each provenance entry as a numbered list item, e.g. "1. step(args)".
# Kept as a distinct function (rather than a mode of format_provenance()) so
# that per-step metadata such as citations can be appended to each numbered
# block without changing format_provenance()'s pipeline layout.
#
# Each step that has one or more entries in citations/*.bib (see
# R/citations.R) gets its formatted citation text appended as indented lines
# underneath that step's numbered entry.
format_provenance_steps <- function(
  x,
  argument_style = c("call", "compact", "full")
) {
  # Not an external function, so we don't bother with real S3 dispatch here.
  if (!inherits(x, "micropraxis_provenance")) {
    stop_internal(
      "x must be a micropraxis_provenance object",
      call = quote(print(x))
    )
  }

  argument_style <- match_choice(
    argument_style,
    choices = c("call", "compact", "full"),
    argument_name = "argument_style",
    call = quote(print(x))
  )

  entries <- Map(
    function(entry, i, first_call) {
      header <- sprintf(
        "%d. %s [micropraxis %s]",
        i,
        format_step_entry(entry, first_call, argument_style),
        entry$version
      )

      citation_lines <- step_citation_text(entry$step)

      if (length(citation_lines) == 0) {
        return(header)
      }

      paste(
        c(header, paste0("   ", citation_lines)),
        collapse = "\n"
      )
    },
    x,
    seq_along(x),
    seq_along(x) == 1
  )

  paste(unlist(entries), collapse = "\n")
}

#' Print micropraxis provenance objects
#'
#' @rdname print
#'
#' @param x A micropraxis object to print.
#' @param layout Which layout to use when printing provenance. `"pipeline"`
#'   (the default) renders the steps as a single `|>` chain. `"steps"` renders
#'   them as a numbered list, one step per line, with the micropraxis version
#'   that ran each step.
#' @param argument_style How to render each step's arguments. `"call"` (the
#'   default) shows the original unevaluated call, e.g. variable names as
#'   written in the user's code. `"compact"` summarizes each evaluated
#'   argument value with an internal summarizer (e.g. `<10 x 5 matrix>`).
#'   `"full"` deparses the full evaluated argument value, with no truncation;
#'   this can produce very long output for large objects.
#' @param ... Not used by the provenance method, where `layout` and
#'   `argument_style` must be named in full and anything else is an error.
#'
#' @export
print.micropraxis_provenance <- function(
  x,
  ...,
  layout = c("pipeline", "steps"),
  argument_style = c("call", "compact", "full")
) {
  check_object_version(x, call = quote(print(x)))

  # `...` comes before the options because R partially matches the names of
  # arguments before `...` (`print(x, arg = "full")` would set
  # `argument_style`), which would make abbreviations part of the public API.
  # Anything that lands in `...` is then a positional, abbreviated, or
  # misspelled option, so reject it rather than silently ignore it.
  if (...length() > 0L) {
    stop_assertion(
      "Arguments after `x` must be `layout` or `argument_style`, named in full",
      call = quote(print(x))
    )
  }

  layout <- match_choice(
    layout,
    choices = c("pipeline", "steps"),
    argument_name = "layout",
    call = quote(print(x))
  )
  argument_style <- match_choice(
    argument_style,
    choices = c("call", "compact", "full"),
    argument_name = "argument_style",
    call = quote(print(x))
  )

  text <- switch(
    layout,
    pipeline = format_provenance(x, argument_style = argument_style),
    steps = format_provenance_steps(
      x,
      argument_style = argument_style
    )
  )

  cat(text, "\n")
  invisible(x)
}
