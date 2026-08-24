# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `permanova` object constructor. Does no validation.
new_permanova <- function(
  f_value,
  f_values_null_distribution,
  p_value,
  provenance
) {
  structure(
    list(
      f_value = f_value,
      f_values_null_distribution = f_values_null_distribution,
      p_value = p_value,
      provenance = provenance
    ),
    class = c(
      "micropraxis_permanova",
      "micropraxis"
    )
  )
}


# Internal `permanova` object constructor. Does no validation.
new_quantified_permanova <- function(
  f_value,
  f_value_variance,
  replicate_f_values,
  f_values_null_distribution,
  p_value,
  provenance
) {
  structure(
    list(
      f_value = f_value,
      f_value_variance = f_value_variance,
      replicate_f_values = replicate_f_values,
      f_values_null_distribution = f_values_null_distribution,
      p_value = p_value,
      provenance = provenance
    ),
    class = c(
      "micropraxis_quantified_permanova",
      "micropraxis_permanova",
      "micropraxis"
    )
  )
}

#' Test whether an object is a PERMANOVA result.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_permanova <- function(x) inherits(x, "micropraxis_permanova")

#' Test whether an object is a quantified PERMANOVA result.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_quantified_permanova <- function(x) {
  inherits(x, "micropraxis_quantified_permanova")
}

#' PERMANOVA: Permutational Multivariate Analysis of Variance
#'
#' @param x An object
#'
#' @param grouping_variable The name of the grouping variable to use
#'
#' @param permutation_count The number of permutations to use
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
permanova.micropraxis_mpd <- function(
  x,
  grouping_variable,
  permutation_count
) {
  validate_mpd(x)

  # TODO: I think this should only be Aitchison distance, so require CLR values here.
  assert_data_type(x, allowed = "clr", call = "permanova")

  # Make a tiny metadata table that we will use for the permanova
  metadata <- data.frame(
    Sample = rownames(sample_data(x)),
    # TODO: assert that the grouping variable is present
    Variable = sample_data(x)[, grouping_variable, drop = FALSE],
    row.names = rownames(sample_data(x))
  )

  sample_distances <- stats::dist(counts(x), method = "euclidean")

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

  new_permanova(
    f_value = the_permanova$f_value,
    f_values_null_distribution = f_null,
    p_value = do_p_value(the_permanova$f_value, f_null),
    provenance = provenance(x) |>
      append_step(
        step = "permanova",
        args = list(
          grouping_variable = grouping_variable,
          permutation_count = permutation_count
        ),
        call = match.call()
      )
  )
}

#' @rdname permanova
#' @export
#'
permanova.micropraxis_dirichlet_community_estimates <- function(
  x,
  grouping_variable,
  permutation_count
) {
  validate_community_estimates(x)

  # Just do it on community estimate for now

  # TODO: I think this should only be Aitchison distance, so require CLR values here.
  assert_data_type(x, allowed = "clr", call = "permanova")

  # Make a tiny metadata table that we will use for the permanova
  metadata <- data.frame(
    Sample = rownames(sample_data(x)),
    # TODO: assert that the grouping variable is present
    Variable = sample_data(x)[, grouping_variable, drop = FALSE],
    row.names = rownames(sample_data(x))
  )

  replicate_result <- lapply(replicates(x), function(replicate) {
    sample_distances <- stats::dist(replicate, method = "euclidean")

    replicate_permanova <- do_permanova(
      sample_distances = sample_distances,
      metadata = metadata,
      grouping_variable = grouping_variable
    )

    replicate_f_null <- sapply(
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

    list(
      replicate_permanova = replicate_permanova,
      replicate_f_null = replicate_f_null
    )
  })

  f_null <- replicate_result |>
    sapply(function(result) {
      result$replicate_f_null
    }) |>
    as.vector()

  replicate_f_values <- replicate_result |>
    sapply(function(result) {
      result$replicate_permanova$f_value
    })

  f_value <- mean(replicate_f_values)

  new_quantified_permanova(
    f_value = f_value,
    f_value_variance = stats::var(replicate_f_values),
    replicate_f_values = replicate_f_values,
    f_values_null_distribution = f_null,
    p_value = do_p_value(f_value, f_null),
    provenance = provenance(x) |>
      append_step(
        step = "permanova",
        args = list(
          grouping_variable = grouping_variable,
          permutation_count = permutation_count
        ),
        call = match.call()
      )
  )
}

do_p_value <- function(f_value, f_null) {
  (sum(f_null >= f_value) + 1) / (length(f_null) + 1)
}

do_permanova <- function(sample_distances, metadata, grouping_variable) {
  ss_total <- sum_of_squares(sample_distances)

  within_group_sample_distances <- group_by(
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
