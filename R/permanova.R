# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `permanova` object constructor. Does no validation.
new_permanova <- function(
  f_value,
  f_value_null_distribution,
  p_value,
  provenance
) {
  new_micropraxis_object(
    list(
      f_value = f_value,
      f_value_null_distribution = f_value_null_distribution,
      p_value = p_value
    ),
    class = "micropraxis_permanova",
    attributes = list(micropraxis_provenance = provenance)
  )
}

# Called at the end of permanova() to verify the package produced a well-formed
# object. Throws internal_error on failure.
audit_permanova <- function(x) {
  audit_object_version(x)
}


#' PERMANOVA: Permutational Multivariate Analysis of Variance
#'
#' @param x An object
#'
#' @param grouping_variable The name of the sample data column whose levels
#'   define the groups. It must have no `NA` values (remove or impute them
#'   first), at least two levels, and at least one level with more than one
#'   sample.
#'
#' @param permutation_count The number of permutations to use, a whole number
#'   of at least 1.
#'
#' @return A `micropraxis_permanova` object (see [micropraxis_classes]), a list
#'   with these fields:
#'   \describe{
#'     \item{`f_value`}{The pseudo-F statistic of the observed grouping, a
#'       single number.}
#'     \item{`f_value_null_distribution`}{A numeric vector of the pseudo-F
#'       statistics with the grouping permuted, one per permutation.}
#'     \item{`p_value`}{The permutation p-value, a single number: the share of
#'       the observed and permuted statistics that are at least `f_value`,
#'       `(sum(f_value_null_distribution >= f_value) + 1) /
#'       (permutation_count + 1)`.}
#'   }
#'   The provenance is available with [provenance()].
#'
#' @section Validation: PERMANOVA and its permutation p-value are described in
#' Anderson (2001). This implementation follows scikit-bio's (Aton et al. 2026).
#'
#' @references
#'
#' Anderson, Marti J. 2001. “A New Method for Non-parametric Multivariate
#' Analysis of Variance: NON-PARAMETRIC MANOVA FOR ECOLOGY.” Austral Ecology 26
#' (1): 32–46.
#'
#' Aton, Matthew, Daniel McDonald, Jorge Cañardo Alastuey, et al. 2026.
#' “Scikit-Bio: A Fundamental Python Library for Biological Omic Data Analysis.”
#' Nature Methods 23 (2): 274–76.
#'
#' @export
#'
permanova <- function(x, grouping_variable, permutation_count) {
  UseMethod("permanova")
}

#' @rdname permanova
#' @export
#'
permanova.default <- function(x, grouping_variable, permutation_count) {
  stop_dispatch(
    generic = "permanova",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}


#' @rdname permanova
#' @export
#'
permanova.micropraxis_dataset <- function(
  x,
  grouping_variable,
  permutation_count
) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)

  assert_data_type(x, allowed = "clr", call = user_call)

  assert_grouping_variable(
    x$sample_data,
    grouping_variable = grouping_variable,
    call = user_call
  )

  assert_whole_number_at_least_one(
    permutation_count,
    argument = "permutation_count",
    call = user_call
  )

  # These are the two cases scikit-bio rejects. Otherwise the pseudo-F has a
  # zero denominator degrees of freedom (every group a single sample) or a zero
  # numerator degrees of freedom (one group), giving NaN or Inf. Groups with a
  # single sample are fine otherwise: they add nothing to the within-group sum
  # of squares.
  group_count <- length(unique(x$sample_data[, grouping_variable]))
  if (group_count < 2) {
    stop_argument(
      "permanova needs at least 2 levels in the grouping variable",
      call = user_call
    )
  }
  if (group_count == nrow(x$counts)) {
    stop_argument(
      paste(
        "permanova needs at least one level of the grouping variable with",
        "more than one sample"
      ),
      call = user_call
    )
  }

  # Make a tiny metadata table that we will use for the permanova. It holds only
  # the grouping variable, keyed by the sample ID row names, so no column of our
  # own can share a name with it and be grouped on instead.
  metadata <- x$sample_data[, grouping_variable, drop = FALSE]

  sample_distances <- stats::dist(x$counts, method = "euclidean")

  the_permanova <- do_permanova(
    sample_distances = sample_distances,
    metadata = metadata,
    grouping_variable = grouping_variable
  )

  f_null <- sapply(
    seq_len(permutation_count),
    function(i) {
      permuted_metadata <- permute_column(
        metadata,
        column = grouping_variable
      )
      result <- do_permanova(
        sample_distances,
        permuted_metadata,
        grouping_variable
      )
      result$f_value
    }
  )

  permanova_result <- new_permanova(
    f_value = the_permanova$f_value,
    f_value_null_distribution = f_null,
    p_value = do_p_value(the_permanova$f_value, f_null),
    provenance = provenance(x) |>
      append_step(
        step = "permanova",
        arguments = list(
          grouping_variable = grouping_variable,
          permutation_count = permutation_count
        ),
        call = match.call()
      )
  )

  audit_permanova(permanova_result)

  permanova_result
}


do_permanova <- function(sample_distances, metadata, grouping_variable) {
  ss_total <- sum_of_squares(sample_distances)

  within_group_sample_distances <- split_by_variable(
    as.matrix(sample_distances),
    metadata,
    grouping_variable
  ) |>
    lapply(function(x) {
      # The rows of this only include samples in the group, but the columns
      # include all samples, so we need to select only those samples represented
      # in the rows.
      x[, rownames(x)]
    }) |>
    lapply(stats::as.dist) |>
    lapply(sum_of_squares)

  ss_within_group <- within_group_sample_distances |> unlist() |> sum()

  ss_between_group <- ss_total - ss_within_group

  group_count <- length(within_group_sample_distances)
  sample_count <- attr(sample_distances, "Size")

  f_value <- (ss_between_group / (group_count - 1)) /
    (ss_within_group / (sample_count - group_count))

  list(
    ss_total = ss_total,
    ss_within_group = ss_within_group,
    ss_between_group = ss_between_group,
    f_value = f_value
  )
}

# This takse a `dist` object
sum_of_squares <- function(x) sum(x^2) / attr(x, "Size")
