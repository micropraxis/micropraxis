# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Read the provenance of an object from any version of micropraxis
#'
#' @description
#' Reads the provenance of a micropraxis object, even one created by a
#' different major version of micropraxis, so you can see how it was made and
#' rerun those steps with the version you have installed. Every other
#' micropraxis function, including [provenance()], refuses objects from a
#' different major version.
#'
#' Reading across major versions is best effort. When the object comes from a
#' different major version, `read_provenance()` warns, and rerunning its steps
#' with the installed version may give different results, since a major version
#' can change what micropraxis computes. When the installed version doesn't
#' know how that major version stores provenance, it makes a best guess, and
#' when even that fails, it stops with a `micropraxis_version_error`.
#'
#' Unlike the rest of the package, `read_provenance()` is not covered by the
#' compatibility rules for saved objects (see
#' `vignette("reproducibility_versioning")`).
#'
#' @param x A micropraxis object with provenance, such as a dataset or a
#'   result, or a provenance object.
#'
#' @return A data frame with one row per step, in the order the steps ran, and
#'   the character columns:
#'   - `step`: the name of the function that ran the step.
#'   - `call`: the call as written, with the object it was applied to left out
#'     for every step but the first, as in a `|>` pipeline.
#'   - `version`: the micropraxis version that ran the step, or `NA` for
#'     objects created before versions were recorded.
#'
#' @seealso [provenance()] to get the provenance of an object from the
#'   installed major version.
#'
#' @examples
#' x <- micropraxis(counts = moving_pictures$counts) |>
#'   select_features(keep = 1:5)
#'
#' read_provenance(x)
#'
#' @export
read_provenance <- function(x) UseMethod("read_provenance")

# There are no class methods, only a default that handles every class: the
# class names stored in an object from another major may not exist in the
# installed version, so dispatching on them can't be relied on.
#
#' @rdname read_provenance
#' @export
read_provenance.default <- function(x) {
  user_call <- sys.call(-1L)

  if (!inherits(x, "micropraxis")) {
    stop_dispatch(
      generic = "read_provenance",
      actual_class = class(x),
      call = user_call
    )
  }

  object_version <- object_major_version(x)
  current_version <- micropraxis_major_version()
  same_major <- object_version == current_version

  # unclass() so that reading never goes through methods that assume the
  # installed version's structure.
  steps <- if (inherits(x, "micropraxis_provenance")) {
    unclass(x)
  } else {
    provenance <- attr(x, "micropraxis_provenance", exact = TRUE)
    if (!is.null(provenance)) unclass(provenance)
  }

  if (is.null(steps) && same_major) {
    stop_argument(
      sprintf("A \"%s\" object has no provenance.", class(x)[1]),
      call = user_call
    )
  }

  reader <- provenance_readers[[as.character(object_version)]]
  guessed <- is.null(reader)
  if (guessed) {
    # Layout 1 is the most basic one, a list of step names and calls, so it is
    # the layout most likely to still fit an object from a major version
    # without a reader.
    reader <- read_provenance_v1
  }

  table <- if (!is.null(steps)) reader(steps)

  if (is.null(table)) {
    # A same-major object always has its reader, so it can only get here with
    # provenance that doesn't fit the layout this version writes.
    if (same_major) {
      stop_internal(
        "Provenance doesn't fit the layout of the running major version.",
        context = list(object_version = object_version),
        call = user_call
      )
    }

    stop_version(
      message = version_error_message(
        object_version,
        current_version,
        suggest_read_provenance = FALSE
      ),
      object_version = object_version,
      current_version = current_version,
      call = user_call
    )
  }

  if (!same_major) {
    warn_micropraxis(
      read_provenance_warning_message(object_version, guessed),
      context = list(
        object_version = object_version,
        current_version = current_version
      ),
      call = user_call
    )
  }

  table
}

read_provenance_warning_message <- function(object_version, guessed) {
  installed_version <- micropraxis_version()

  how_read <- if (guessed) {
    sprintf(
      paste(
        "micropraxis %s doesn't know how micropraxis %d.x stores provenance,",
        "so this is a best guess and may be incomplete or wrong."
      ),
      installed_version,
      object_version
    )
  } else {
    "Its provenance was read on a best-effort basis."
  }

  paste0(
    sprintf("This object was created by micropraxis %d.x, ", object_version),
    sprintf("but micropraxis %s is installed. ", installed_version),
    how_read,
    sprintf(
      " Rerunning these steps with micropraxis %s may give different results.",
      installed_version
    )
  )
}

# Provenance layouts --------------------------------------------------------
#
# A reader turns one provenance layout into the table read_provenance()
# returns, or returns NULL if `steps` doesn't fit that layout. Readers are
# named by layout, not by major version, so a new reader is needed only when a
# major version changes how provenance is stored. Readers for old layouts stay
# as they are, since saved objects in those layouts never change.

# Layout 1: a list of steps, each a list with `step` (the step name),
# `arguments`, `call` (the call as recorded), and `version` (the full version
# that ran it). Objects from before per-step versions were recorded have no
# `version`.
read_provenance_v1 <- function(steps) {
  if (!is.list(steps) || !all(vapply(steps, is_v1_step, logical(1)))) {
    return(NULL)
  }

  data.frame(
    step = vapply(steps, function(entry) entry[["step"]], character(1)),
    call = vapply(
      seq_along(steps),
      function(index) format_v1_call(steps[[index]], index),
      character(1)
    ),
    version = vapply(steps, v1_step_version, character(1)),
    stringsAsFactors = FALSE
  )
}

is_v1_step <- function(entry) {
  is.list(entry) &&
    is.character(entry[["step"]]) &&
    length(entry[["step"]]) == 1 &&
    !is.na(entry[["step"]]) &&
    is.call(entry[["call"]])
}

# Like step_call(), but kept separate so this reader stays fixed when the
# printing code changes: name the call after its step, and drop the first
# argument of every step but the first, since it is the previous step's output.
format_v1_call <- function(entry, index) {
  call <- entry[["call"]]
  call[[1]] <- as.name(entry[["step"]])

  if (index > 1 && length(call) > 1) {
    call <- call[-2]
  }

  deparse1(call)
}

v1_step_version <- function(entry) {
  version <- entry[["version"]]

  if (is.character(version) && length(version) == 1) {
    version
  } else {
    NA_character_
  }
}

# The reader for each major version's provenance layout. Every major version
# needs an entry, including the running one, even if its layout is the same as
# the previous major's (a test checks this).
provenance_readers <- list(
  "1" = read_provenance_v1
)
