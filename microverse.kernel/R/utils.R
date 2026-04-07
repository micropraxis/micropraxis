# SPDX-License-Identifier: MIT
# Copyright (c) 2026 microverse kernel authors

# TODO: almost surely won't need this.
`%||%` <- function(x, y) if (is.null(x)) y else x


# Returns the names of columns with NA values in a data frame.
columns_with_na_values <- function(df) {
  has_na <- apply(df, 2, function(column) any(is.na(column)))
  names(has_na)[has_na]
}
