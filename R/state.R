# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# State is internal: a dataset stores it in its `micropraxis_state` attribute,
# so it is not part of the public API.

# Internal state object constructor. Does no validation.
new_state <- function(
  data_type,
  log_base,
  winsorized,
  user_replaced_zeros,
  grouped_by,
  features_grouped_by_taxonomy_level
) {
  new_micropraxis_object(
    list(
      data_type = data_type,
      log_base = log_base,
      winsorized = winsorized,
      user_replaced_zeros = user_replaced_zeros,
      grouped_by = grouped_by,
      features_grouped_by_taxonomy_level = features_grouped_by_taxonomy_level
    ),
    class = "micropraxis_state"
  )
}

# TODO: this is really checking the state object as a whole too, not just fields.
check_state_fields <- function(x, stop_fn) {
  errors <- character(0)

  class_good <- inherits(x, "micropraxis_state")
  if (!class_good) {
    errors <- append(errors, "state must be an object with class 'state'")
  }

  allowed_data_types <- c("counts", "clr")
  data_type_good <- is.character(x$data_type) &&
    length(x$data_type) == 1 &&
    x$data_type %in% allowed_data_types
  if (!data_type_good) {
    errors <- append(
      errors,
      "data_type must be one of 'counts', 'clr'"
    )
  }

  # TODO: test
  #
  # TODO: grouped_by must refer to a legit variable. But, if this
  # isn't public then it should be okay unless we pkg authors made a mistake.
  grouped_by_good <- is.null(x$grouped_by) ||
    (is.character(x$grouped_by) && length(x$grouped_by) == 1)
  if (!grouped_by_good) {
    errors <- append(
      errors,
      "grouped_by must be a character scalar or NULL"
    )
  }

  # TODO: test
  #
  # TODO: grouped_by must refer to a legit variable. But, if this
  # isn't public then it should be okay unless we pkg authors made a mistake.
  features_grouped_by_taxonomy_level_good <- is.null(
    x$features_grouped_by_taxonomy_level
  ) ||
    (is.character(x$features_grouped_by_taxonomy_level) &&
      length(x$features_grouped_by_taxonomy_level) == 1)
  if (!features_grouped_by_taxonomy_level_good) {
    errors <- append(
      errors,
      "features_grouped_by_taxonomy_level must be a character scalar or NULL"
    )
  }

  winsorized_good <- is.logical(x$winsorized) && length(x$winsorized) == 1
  if (!winsorized_good) {
    errors <- append(errors, "winsorized must be a logical scalar")
  }

  user_replaced_zeros_good <- is.logical(x$user_replaced_zeros) &&
    length(x$user_replaced_zeros) == 1
  if (!user_replaced_zeros_good) {
    errors <- append(errors, "user_replaced_zeros must be a logical scalar")
  }

  log_base_good <- is.null(x$log_base) || !is_invalid_log_base(x$log_base)
  if (!log_base_good) {
    errors <- append(
      errors,
      "log base must either be NULL or a valid number finite positive number other than 1"
    )
  }

  # TODO split this up into two error messages
  is_clr <- identical(x$data_type, "clr")
  log_base_presence_good <- is_clr != is.null(x$log_base)
  if (!log_base_presence_good) {
    errors <- append(
      errors,
      "if data_type is 'clr', then log_base must be set, else, it should not be set"
    )
  }

  # Show users a semi-nice looking summary of all errors
  if (length(errors) > 0) {
    errors <- sapply(errors, function(error_message) {
      paste0("\n  - ", error_message)
    })
    error_message <- paste(errors, collapse = "")
    stop_fn(error_message)
  }

  x
}

# Called when constructing an state object from user-supplied inputs.
# Throws argument_error on failure.
#
# TODO: will user ever be constructing state directly? E.g., we don't have a
# `state` constructor that is public. So is this function even needed?
validate_state <- function(x) {
  check_state_fields(x, stop_fn = stop_argument)
}

# Called at the end of state-producing functions to verify the package produced
# a well-formed object. Throws internal_error on failure.
audit_state <- function(x) {
  audit_object_version(x)
  check_state_fields(x, stop_fn = stop_internal)
}


# TODO: worth writing a comment or two about what "stop" is (ie the function)

# TODO: slightly confusing that these assertions work on the dataset and not the state object. Probably should make them all work on the state object.

assert_zeros_absent <- function(x, call) {
  if (isTRUE(has_zeros(x$counts))) {
    stop_state(
      message = sprintf(
        paste0(
          "cannot apply '%s': zeros are present in the counts matrix; ",
          "call a zero replacing function before %s()"
        ),
        called_function_name(call),
        called_function_name(call)
      ),
      current = "count table has zeros",
      expected = "count table has no zeros",
      call = call
    )
  }

  invisible(NULL)
}

assert_zeros_present <- function(x, call) {
  if (!isTRUE(has_zeros(x$counts))) {
    stop_state(
      message = sprintf(
        "cannot apply '%s': no zeros remain in the counts matrix.",
        called_function_name(call)
      ),
      current = "count table has no zeros",
      expected = "count table has zeros",
      call = call
    )
  }

  invisible(NULL)
}

# A zero-replacement method that leaves zeros behind breaks its contract, and
# clr() would later tell the user to replace zeros they just replaced. Methods
# with known failure modes should reject the input up front (argument error) or
# detect the failure themselves (data error); this only catches the rest, so a
# failure here is a package bug. Only counts are checked: a CLR value can be
# exactly 0 when a feature equals the geometric mean of its sample.
audit_zeros_replaced <- function(x) {
  state <- attr(x, "micropraxis_state", exact = TRUE)
  if (
    data_type(x) == "counts" &&
      isTRUE(has_user_replaced_zeros(state)) &&
      has_zeros(x$counts)
  ) {
    stop_internal("zeros remain in the counts after zero replacement")
  }

  invisible(x)
}

has_zeros <- function(x) {
  any(x == 0, na.rm = TRUE)
}

is_winsorized <- function(state) {
  state$winsorized
}

has_user_replaced_zeros <- function(state) {
  state$user_replaced_zeros
}


refute_winsorized <- function(state, call) {
  if (isTRUE(is_winsorized(state))) {
    stop_state(
      message = sprintf(
        "cannot apply %s: counts have already been winsorized",
        called_function_name(call)
      ),
      current = "count table is winsorized",
      expected = "count table is not winsorized",
      call = call
    )
  }

  invisible(NULL)
}

refute_user_replaced_zeros <- function(state, call) {
  if (isTRUE(has_user_replaced_zeros(state))) {
    stop_state(
      message = sprintf(
        "cannot apply %s: zero replacement has already been performed on counts",
        called_function_name(call)
      ),
      current = "zero replacement has already happend",
      expected = "zero replacement has not already happened",
      call = call
    )
  }

  invisible(NULL)
}

is_grouped <- function(state) {
  !is.null(state$grouped_by)
}

are_features_grouped_by_taxonomy <- function(state) {
  !is.null(state$features_grouped_by_taxonomy_level)
}

refute_grouped <- function(state, call) {
  if (isTRUE(is_grouped(state))) {
    stop_state(
      message = sprintf(
        "cannot apply %s: data is grouped",
        called_function_name(call)
      ),
      current = "data is grouped",
      expected = "data is not grouped",
      call = call
    )
  }

  invisible(NULL)
}

refute_features_grouped_by_taxonomy <- function(state, call) {
  if (isTRUE(are_features_grouped_by_taxonomy(state))) {
    stop_state(
      message = sprintf(
        "cannot apply %s: data has features grouped by taxonomy",
        called_function_name(call)
      ),
      current = "data has features grouped by taxonomy",
      expected = "data does not have features grouped by taxonomy",
      call = call
    )
  }

  invisible(NULL)
}
