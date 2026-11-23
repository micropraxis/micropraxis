# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `permdisp` object constructor. Does no validation.
new_quantified_permdisp <- function(
  ordination,
  ordination_variance,
  centroids,
  centroids_variance,
  group_distances,
  f_value_mean,
  f_value_variance,
  replicate_f_values,
  f_values_null_distribution,
  p_value,
  provenance
) {
  structure(
    list(
      ordination = ordination,
      ordination_variance = ordination_variance,
      centroids = centroids,
      centroids_variance = centroids_variance,
      group_distances = group_distances,
      f_value_mean = f_value_mean,
      f_value_variance = f_value_variance,
      replicate_f_values = replicate_f_values,
      f_values_null_distribution = f_values_null_distribution,
      p_value = p_value,
      provenance = provenance
    ),
    class = c(
      "micropraxis_quantified_permdisp",
      "micropraxis_permdisp",
      "micropraxis"
    )
  )
}

#' Test whether an object is a quantified PERMDISP result.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_quantified_permdisp <- function(x) {
  inherits(x, "micropraxis_quantified_permdisp")
}

#' @rdname permdisp
#' @export
permdisp.micropraxis_dirichlet_community_estimates <- function(
  x,
  grouping_variable,
  permutation_count,
  ordination_max_dimensions
) {
  validate_community_estimates(x)

  assert_data_type(x, allowed = "clr", call = "permdisp")

  sample_count <- nrow(community_estimate(x))

  # There must be at least two levels in the grouping variable
  unique_levels_in_grouping_variable <- sample_data(x)[, grouping_variable] |>
    unique()
  if (length(unique_levels_in_grouping_variable) < 2) {
    stop_assertion("permdisp needs at least 2 levels in the grouping variable")
  }

  # There must be at least two samples with each level of the grouping variable
  sample_count_per_grouping_level <- sample_data(x)[, grouping_variable] |>
    table()
  if (any(sample_count_per_grouping_level < 2)) {
    bad_levels <- names(sample_count_per_grouping_level[
      sample_count_per_grouping_level < 2
    ]) |>
      paste(collapse = ", ")

    msg <- paste0(
      "Each level of the grouping variable must have at least two samples. These didn't: ",
      bad_levels,
      collapse = ""
    )
    stop_assertion(msg)
  }

  if (sample_count < 2) {
    stop_assertion("permdisp needs at least 2 samples")
  }

  # Adjust the `k` param for cmdscale
  ordination_max_dimensions <- min(ordination_max_dimensions, sample_count - 1)

  # NOTE: do everything with a replicate in one go, as a future version of the
  # pkg will calculate replicates on demand rather than all at once.

  replicate_info <- lapply(replicates(x), function(counts) {
    do_permdisp(
      counts = counts,
      sample_data = sample_data(x),
      grouping_variable = grouping_variable,
      permutation_count = permutation_count,
      ordination_max_dimensions = ordination_max_dimensions
    )
  })

  points <- lapply(replicate_info, function(info) {
    info$ordination$points
  }) |>
    fix_ordination_signs()

  points_mean <- points |>
    simplify2array() |>
    apply(c(1, 2), mean)
  points_variance <- points |>
    simplify2array() |>
    apply(c(1, 2), stats::var)

  # We have to do it like this because we need to fix the signs of the ordination on all the points before taking mean and variance.
  centroids_mean <- lapply(points, function(pts) {
    group_by(
      pts,
      metadata = sample_data(x),
      variable = grouping_variable
    ) |>
      lapply(centroid)
  }) |>
    simplify2array() |>
    apply(1, function(z) {
      z |> simplify2array() |> apply(1, mean)
    }) |>
    t()

  centroids_variance <- lapply(points, function(pts) {
    group_by(
      pts,
      metadata = sample_data(x),
      variable = grouping_variable
    ) |>
      lapply(centroid)
  }) |>
    simplify2array() |>
    apply(1, function(z) {
      z |> simplify2array() |> apply(1, stats::var)
    }) |>
    t()

  # The names of the groups are extracted from the first replicate. These should
  # be the same across all replicates. (If they aren't, then we have bigger
  # problems upstream.)
  group_names <- names(replicate_info[[1]]$group_data)

  # lapply on the group names forces a list to be output, one entry per group
  # name.
  #
  # for each group name, we get an entry in the list that holds the
  # samples-in-group X replicates matrix
  #
  # You can take the mean and variance of these to get posterior mean and
  # variance for the sample distances
  group_distances <- lapply(group_names, function(group_name) {
    # we go through each replicate and pull the distances for that group name.
    #
    # this will be a samples-in-group X replicates matrix
    sapply(replicate_info, function(info) {
      info$group_data[[group_name]]$distances
    })
  })

  # make sure the names in the list are the group names
  names(group_distances) <- group_names

  group_distances_mean <- sapply(group_distances, function(group) {
    group |> apply(1, mean)
  })
  group_distances_variance <- sapply(group_distances, function(group) {
    group |> apply(1, stats::var)
  })

  if (
    !isTRUE(all.equal(
      names(group_distances_mean),
      names(group_distances_variance)
    ))
  ) {
    stop_internal(
      "group_distances_mean and group_distances_variance have different names"
    )
  }

  group_distances_table <- Reduce(
    rbind,
    lapply(names(group_distances_mean), function(name) {
      distances <- group_distances_mean[[name]]
      variances <- group_distances_variance[[name]]
      if (!isTRUE(all.equal(names(distances), names(variances)))) {
        stop_internal("distances and variances have different names")
      }

      data.frame(
        group = name,
        sample = names(distances),
        distance = distances,
        variance = variances,
        error = sqrt(variances)
      )
    })
  )

  dimension_names <- paste0("PC", seq_len(ncol(points_mean)))

  replicate_f_values <- sapply(replicate_info, function(info) {
    info$f_value
  })

  f_null <- sapply(replicate_info, function(info) {
    info$f_value_null_distribution
  }) |>
    as.vector()

  f_value_mean <- mean(replicate_f_values)
  f_value_variance <- stats::var(replicate_f_values)

  p_value <- do_p_value(f_value_mean, f_null)

  new_quantified_permdisp(
    # TODO: assert that all the dimensions are the same
    ordination = points_mean |> `colnames<-`(dimension_names),
    ordination_variance = points_variance |> `colnames<-`(dimension_names),
    centroids = centroids_mean |> `colnames<-`(dimension_names),
    centroids_variance = centroids_variance |> `colnames<-`(dimension_names),
    group_distances = group_distances_table,
    f_value_mean = f_value_mean,
    f_value_variance = f_value_variance,
    replicate_f_values = replicate_f_values,
    f_values_null_distribution = f_null,
    p_value = p_value,
    provenance = provenance(x) |>
      append_step(
        step = "permdisp",
        args = list(
          grouping_variable = grouping_variable,
          permutation_count = permutation_count,
          ordination_max_dimensions = ordination_max_dimensions
        ),
        call = match.call()
      )
  )
}
