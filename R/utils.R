# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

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
    stop_argument(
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
    stop_argument(
      paste(argument, "must be a whole number of at least 1"),
      call = call
    )
  }

  invisible(value)
}


# Validates the `keep` argument of select_samples() and select_features() and
# returns a logical mask over `all_ids`. `kind` is "sample" or "feature".
#
# `keep` is a set, not an ordered reindex: the mask keeps the dataset's order.
# Everything ambiguous is rejected rather than given R's subsetting meaning
# (negative = exclude, 0 = ignored, 2.7 = 2, duplicates collapse), because
# relaxing a rejection later is a minor change but tightening one is a major
# change.
selection_mask <- function(keep, all_ids, kind, call) {
  if (is.function(keep)) {
    stop_argument(
      paste0(
        "'keep' must be a character or numeric vector, not a function. ",
        "Maybe you meant filter_",
        kind,
        "s?"
      ),
      call = call
    )
  }

  if (!is.character(keep) && !is.numeric(keep)) {
    stop_argument(
      "'keep' must be a character or numeric vector",
      call = call
    )
  }

  if (length(keep) < 1) {
    stop_argument("'keep' must contain at least one value", call = call)
  }

  if (anyNA(keep)) {
    stop_argument("'keep' must not contain NA values", call = call)
  }

  duplicates <- unique(keep[duplicated(keep)])
  if (length(duplicates) > 0) {
    stop_argument(
      paste0(
        "'keep' must not contain duplicate values: ",
        paste(duplicates, collapse = ", ")
      ),
      call = call
    )
  }

  if (is.character(keep)) {
    unknown_ids <- setdiff(keep, all_ids)
    if (length(unknown_ids) > 0) {
      stop_argument(
        paste0(
          "unknown ",
          kind,
          " IDs: ",
          paste(unknown_ids, collapse = ", ")
        ),
        call = call
      )
    }

    return(all_ids %in% keep)
  }

  negative_indices <- keep[keep < 0]
  if (length(negative_indices) > 0) {
    stop_argument(
      paste0(
        "'keep' must not contain negative indices: ",
        paste(negative_indices, collapse = ", "),
        ". It lists the ",
        kind,
        "s to retain; to drop ",
        kind,
        "s, use filter_",
        kind,
        "s() with a logical vector"
      ),
      call = call
    )
  }

  # Inf passes this check and is reported as out of bounds below.
  invalid_indices <- keep[keep < 1 | keep != floor(keep)]
  if (length(invalid_indices) > 0) {
    stop_argument(
      paste0(
        "'keep' indices must be whole numbers of at least 1: ",
        paste(invalid_indices, collapse = ", ")
      ),
      call = call
    )
  }

  out_of_bounds_indices <- keep[keep > length(all_ids)]
  if (length(out_of_bounds_indices) > 0) {
    stop_argument(
      paste0(
        "'keep' contains at least one index that is out of bounds: ",
        paste(out_of_bounds_indices, collapse = ", ")
      ),
      call = call
    )
  }

  seq_along(all_ids) %in% keep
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
    stop_argument(
      "`grouping_variable` must be a single sample data column name",
      call = call
    )
  }

  if (grouping_variable %not_in% colnames(sample_data)) {
    stop_argument(
      paste0(
        "`grouping_variable` is not a column of the sample data: ",
        grouping_variable
      ),
      call = call
    )
  }

  if (anyNA(sample_data[, grouping_variable])) {
    stop_argument(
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


# Validates the `group_by` argument of the descriptive statistics functions and
# returns a factor with one entry per sample, whose levels are the groups in
# the order they are reported: factor level order for a factor column, with
# unused levels dropped, otherwise the sorted distinct values.
#
# NA values are rejected rather than dropped (as permanova() does), so that
# every sample is accounted for in a report. Removing them with
# filter_samples() puts the removal in provenance.
#
# Values are sorted with the radix method, which ignores the locale, so the
# group order doesn't depend on the machine.
sample_groups <- function(sample_data, group_by, call) {
  if (!is.character(group_by) || length(group_by) != 1 || is.na(group_by)) {
    stop_argument(
      "`group_by` must be a single sample data column name",
      call = call
    )
  }

  if (group_by %not_in% colnames(sample_data)) {
    stop_argument(
      paste0("`group_by` is not a column of the sample data: ", group_by),
      call = call
    )
  }

  values <- sample_data[[group_by]]

  if (!is.atomic(values)) {
    stop_argument(
      paste0(
        "the `group_by` column must be an atomic vector or a factor: ",
        group_by
      ),
      call = call
    )
  }

  missing_count <- sum(is.na(values))
  if (missing_count > 0) {
    stop_argument(
      paste0(
        "the `group_by` column '",
        group_by,
        "' is NA for ",
        missing_count,
        if (missing_count == 1) " sample" else " samples",
        ". Remove ",
        if (missing_count == 1) "it" else "them",
        " first with filter_samples(), so the removal is recorded in ",
        "provenance."
      ),
      call = call
    )
  }

  labels <- as.character(values)
  if (is.factor(values)) {
    group_order <- levels(values)[levels(values) %in% labels]
  } else {
    # Groups are sorted with the radix method so their order doesn't depend on
    # the locale.
    group_order <- unique(as.character(sort(unique(values), method = "radix")))
  }

  factor(labels, levels = group_order)
}


# Splits the rows of a sample-by-feature count matrix by `groups`, a factor
# with one entry per row. Returns a list of count matrices named and ordered
# by the levels of `groups`. A level with no samples gives a matrix with no
# rows, so callers can report groups that a filter emptied.
split_counts_by_group <- function(counts, groups) {
  lapply(
    split(seq_len(nrow(counts)), groups),
    function(rows) counts[rows, , drop = FALSE]
  )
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
