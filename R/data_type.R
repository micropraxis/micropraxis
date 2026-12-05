# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# The kind of values an object currently holds: "counts" (a dataset from
# micropraxis(), including after zero replacement), "proportions" (community
# estimates), or "clr" (either, after clr()). Functions that need a particular
# kind check it with assert_data_type().
#
# This is internal on purpose: it backs consistency checks, not user analyses.
# Users should learn what was done to their data from provenance.
data_type <- function(x) UseMethod("data_type")

#' @exportS3Method data_type default
#' @noRd
data_type.default <- function(x) {
  stop_dispatch(
    generic = "data_type",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @exportS3Method data_type micropraxis_community_estimates
#' @noRd
data_type.micropraxis_community_estimates <- function(x) {
  check_object_version(x)
  attr(x, "micropraxis_data_type", exact = TRUE)
}

#' @exportS3Method data_type micropraxis_dataset
#' @noRd
data_type.micropraxis_dataset <- function(x) {
  check_object_version(x)
  attr(x, "micropraxis_state", exact = TRUE)$data_type
}

# Throws state error if data_type(x) is not in `allowed`.
# Throws internal_error if data_type(x) is NULL, which indicates
# the dataset was constructed without state initialisation.
assert_data_type <- function(x, allowed, call) {
  current <- data_type(x)

  if (is.null(current)) {
    stop_internal(
      sprintf(
        "data_type is NULL in '%s'; this is a bug in the package",
        called_function_name(call)
      ),
      call = call
    )
  }

  # data_type() is internal, so the message describes the data in words rather
  # than with its codes. The codes stay in `current` and `expected`. What the
  # data hold is described generically ("transformed values"), since the user
  # only needs to see that a transformation is in the way. What a function
  # needs names the transformation, since another one (such as ALR) would not
  # do.
  held_descriptions <- c(
    counts = "counts",
    proportions = "proportions",
    clr = "transformed values"
  )
  needed_descriptions <- c(
    counts = "counts",
    proportions = "proportions",
    clr = "CLR-transformed values"
  )
  unknown <- c(
    setdiff(current, names(held_descriptions)),
    setdiff(allowed, names(needed_descriptions))
  )
  if (length(unknown) > 0) {
    stop_internal(
      sprintf(
        "unknown data_type '%s' in '%s'; this is a bug in the package",
        unknown[[1]],
        called_function_name(call)
      ),
      call = call
    )
  }

  if (!current %in% allowed) {
    stop_state(
      message = sprintf(
        "cannot apply '%s': the data hold %s, but '%s' needs %s",
        called_function_name(call),
        held_descriptions[[current]],
        called_function_name(call),
        paste(needed_descriptions[allowed], collapse = " or ")
      ),
      current = current,
      expected = allowed,
      call = call
    )
  }

  invisible(NULL)
}
