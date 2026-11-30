# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# TODO: this is duplicated in the test helpers
`%||%` <- function(x, y) if (is.null(x)) y else x


`%not_in%` <- function(x, y) !(x %in% y)


# Resolve a choice argument to exactly one of `choices`. Use this instead of
# match.arg(), which also accepts any unambiguous prefix. That would make prefix
# matching part of the public API: adding a choice later could make an
# existing prefix ambiguous and break code that used it.
#
# As with match.arg(), a `value` identical to `choices` is the unsupplied
# default and resolves to the first choice.
match_choice <- function(value, choices, argument_name, call = NULL) {
  if (identical(value, choices)) {
    return(choices[[1L]])
  }

  is_one_of_choices <- is.character(value) &&
    length(value) == 1L &&
    !is.na(value) &&
    value %in% choices

  if (!is_one_of_choices) {
    stop_assertion(
      sprintf(
        "`%s` must be one of %s",
        argument_name,
        paste0("\"", choices, "\"", collapse = ", ")
      ),
      call = call
    )
  }

  value
}


do_p_value <- function(f_value, f_null) {
  (sum(f_null >= f_value) + 1) / (length(f_null) + 1)
}


# Returns the names of columns with NA values in a data frame.
columns_with_na_values <- function(df) {
  has_na <- apply(df, 2, function(column) any(is.na(column)))
  names(has_na)[has_na]
}


# Used for counts the caller chooses, such as permutation_count, where 0 would
# run no permutations and silently give a p-value of 1.
assert_whole_number_at_least_one <- function(value, argument, call) {
  # Should clean up this check a bit.... could be a number >= 0 type check.
  if (
    !is.numeric(value) ||
      is.complex(value) ||
      length(value) != 1 ||
      is.na(value) ||
      !is.finite(value) ||
      value < 1 ||
      value != floor(value)
  ) {
    stop_assertion(
      paste(argument, "must be a whole number of at least 1"),
      call = call
    )
  }

  invisible(value)
}


# Checks that grouping_variable names a sample data column usable for grouping.
#
# NA values are rejected rather than dropped: split() leaves samples with NA out
# of every group while they still count toward the total, which silently
# distorts the test statistic. Dropping them here instead would change which
# samples the test uses without the user asking for it.
assert_grouping_variable <- function(sample_data, grouping_variable, call) {
  if (
    !is.character(grouping_variable) ||
      length(grouping_variable) != 1 ||
      is.na(grouping_variable)
  ) {
    stop_assertion(
      "`grouping_variable` must be a single sample data column name",
      call = call
    )
  }

  if (grouping_variable %not_in% colnames(sample_data)) {
    stop_assertion(
      paste0(
        "`grouping_variable` is not a column of the sample data: ",
        grouping_variable
      ),
      call = call
    )
  }

  if (anyNA(sample_data[, grouping_variable])) {
    stop_assertion(
      paste0(
        "The grouping variable has NA values: ",
        grouping_variable,
        ". Remove or impute these values first."
      ),
      call = call
    )
  }

  invisible(grouping_variable)
}

#' Check if values in the vector are all zero-ish
#'
#' By zero-ish, I mean anything that can be converted to zero with `as.numeric`,
#' and then, anything within the default tolerance set by `all.equal` to zero.
#' That means, `FALSE` and `"0"` would count as zero.
#'
#' @noRd
#'
all_zeroish <- function(x) {
  numeric_x <- suppressWarnings(as.numeric(x))

  zeros <- numeric(length(numeric_x))

  # Failed parse is NA, if the original wasn't NA, then we know the parse failed
  # for at least one item. Anything that fails to parse to a number cannot be
  # zero.
  if (any(is.na(numeric_x) & !is.na(x))) {
    FALSE
  } else {
    isTRUE(all.equal(numeric_x, zeros, check.attributes = FALSE))
  }
}

zero_count_features <- function(x) {
  is_zeroish <- vapply(
    X = seq_len(ncol(x)),
    FUN = function(feature) {
      all_zeroish(x[, feature, drop = FALSE])
    },
    FUN.VALUE = logical(1L)
  )

  which(is_zeroish)
}

zero_count_samples <- function(x) {
  is_zeroish <- vapply(
    X = seq_len(nrow(x)),
    FUN = function(sample) {
      all_zeroish(x[sample, , drop = FALSE])
    },
    FUN.VALUE = logical(1L)
  )

  which(is_zeroish)
}
