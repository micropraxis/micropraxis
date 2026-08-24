# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `permdisp` object constructor. Does no validation.
new_permdisp <- function(
  ordination,
  centroids,
  group_distances,
  f_value,
  f_values_null_distribution,
  p_value,
  provenance
) {
  structure(
    list(
      ordination = ordination,
      centroids = centroids,
      group_distances = group_distances,
      f_value = f_value,
      f_values_null_distribution = f_values_null_distribution,
      p_value = p_value,
      provenance = provenance
    ),
    class = c(
      "micropraxis_permdisp",
      "micropraxis"
    )
  )
}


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

#' Test whether an object is a PERMDISP result.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_permdisp <- function(x) inherits(x, "micropraxis_permdisp")

#' Test whether an object is a quantified PERMDISP result.
#'
#' @param x An object to test.
#' @return A logical scalar.
#' @export
is_quantified_permdisp <- function(x) {
  inherits(x, "micropraxis_quantified_permdisp")
}

#' PERMDISP: Test for Homogeneity of Multivariate Groups Disperisons
#'
#' @param x An object
#'
#' @param grouping_variable TODO
#'
#' @param permutation_count The number of permutations to use
#'
#' @param ordination_max_dimensions TODO
#'
#' @export
#'
permdisp <- function(
  x,
  grouping_variable,
  permutation_count,
  ordination_max_dimensions
) {
  UseMethod("permdisp")
}

#' @rdname permdisp
#' @export
#'
permdisp.default <- function(
  x,
  grouping_variable,
  permutation_count,
  ordination_max_dimensions
) {
  stop_dispatch(
    generic = "permdisp",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

#' @rdname permdisp
#' @export
permdisp.micropraxis_mpd <- function(
  x,
  grouping_variable,
  permutation_count,
  ordination_max_dimensions
) {
  validate_mpd(x)

  assert_data_type(x, allowed = "clr", call = "permdisp")

  sample_count <- nrow(counts(x))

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

  permdisp_info <- do_permdisp(
    counts = counts(x),
    sample_data = sample_data(x),
    grouping_variable = grouping_variable,
    permutation_count = permutation_count,
    ordination_max_dimensions = ordination_max_dimensions
  )

  points <- permdisp_info$ordination$points

  # Gives group levels as rows and the "point" axes as columns
  centroids <- group_by(
    points,
    metadata = sample_data(x),
    variable = grouping_variable
  ) |>
    lapply(centroid) |>
    simplify2array() |>
    t()

  group_names <- names(permdisp_info$group_data)

  group_distances <- lapply(group_names, function(group_name) {
    permdisp_info$group_data[[group_name]]$distances
  })

  # make sure the names in the list are the group names
  names(group_distances) <- group_names

  group_distances_table <- Reduce(
    rbind,
    lapply(names(group_distances), function(name) {
      distances <- group_distances[[name]]

      data.frame(
        group = name,
        sample = names(distances),
        distance = distances
      )
    })
  )

  dimension_names <- paste0("PC", seq_len(ncol(points)))

  f_null <- permdisp_info$f_value_null_distribution

  f_value <- permdisp_info$f_value

  # TODO: shouldn't this be using correction: (sum(f_null >= f_value) + 1) / (length(f_null) + 1)
  p_value <- sum(f_null >= f_value) / length(f_null)

  new_permdisp(
    # TODO: assert that all the dimensions are the same
    ordination = points |> `colnames<-`(dimension_names),
    centroids = centroids |> `colnames<-`(dimension_names),
    group_distances = group_distances_table,
    f_value = f_value,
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

  # TODO: shouldn't this be using correction: (sum(f_null >= f_value) + 1) / (length(f_null) + 1)
  p_value <- sum(f_null >= f_value_mean) / length(f_null)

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

do_cmdscale <- function(distances, max_dimensions) {
  observation_count <- attr(distances, "Size")

  if (max_dimensions > observation_count) {
    stop_internal("max_dimensions must be <= observation_count")
  }

  if (max_dimensions < 1) {
    stop_internal("max_dimensions must be >= 1")
  }

  result <- stats::cmdscale(distances, k = max_dimensions, eig = TRUE)

  eigen_values <- result$eig[seq_len(max_dimensions)]

  # This is our assumption of how cmdscale should treat the eigenvalues
  if (!isTRUE(all.equal(sort(eigen_values, decreasing = TRUE), eigen_values))) {
    stop_internal("expected eigen values to be sorted")
  }

  # TODO: might want to do a "very small" check
  negative_eigen_value_indices <- which(eigen_values < 0)
  if (length(negative_eigen_value_indices) > 0) {
    warning(
      "There were negative eigen values. These eigen values and their corresponding dimensions in the ordination will be zeroed. This can happen when your distances aren't quite Euclidean.  Check your output!"
    )
    # We have some negative eigen values that we need to deal with
    first_negative_eigen_value <- negative_eigen_value_indices[[1]]

    if (first_negative_eigen_value == 1) {
      stop_assertion("all eigen values were negative")
    }

    eigen_values[negative_eigen_value_indices] <- 0

    result$points[, negative_eigen_value_indices] <- 0
  }

  result$eig <- eigen_values

  result
}


permute_column <- function(data_frame, column) {
  result <- data_frame
  result[, column] <- sample(result[, column])
  result
}

# TODO: handle more complex groupings (split can take a list...)

# Returns a list with one element per level of the grouping variable that exists
# in the data.
#
# Names of the resulting list are the unique levels of the grouping variable
# present in the data.
group_by <- function(data, metadata, variable) {
  if (!is.data.frame(metadata)) {
    stop_internal("metadata should be a data.frame")
  }

  if (any(rownames(data) %not_in% rownames(metadata))) {
    stop_internal("Sample IDs in data do not match sample IDs in metadata")
  }

  if (variable %not_in% colnames(metadata)) {
    stop_internal("Grouping variable not found in metadata")
  }

  split(as.data.frame(data), metadata[rownames(data), variable])
}

#' @param data a rectangular data structure where rows are samples/points and
#' columns are dimensions. (e.g., like from an ordination).
#'
#' @return a vector representing a point in the ordination space (eg length same
#' as number of dimensions)
#'
#' @noRd
centroid <- function(data) {
  apply(data, 2, mean)
}

`%not_in` <- function(x, y) {
  !(x %in% y)
}


do_permdisp <- function(
  counts,
  sample_data,
  grouping_variable,
  permutation_count,
  ordination_max_dimensions
) {
  distance <- stats::dist(counts, method = "euclidean")

  ordination <- do_cmdscale(
    distance,
    max_dimensions = ordination_max_dimensions
  )

  grouped_points <- ordination$points |>
    group_by(metadata = sample_data, variable = grouping_variable)

  group_centroids <- lapply(grouped_points, centroid)

  # If these don't match then we've messed something up
  if (!isTRUE(all.equal(names(grouped_points), names(group_centroids)))) {
    stop_internal(
      "names don't match between grouped_points and group_centroids"
    )
  }

  # Returns the points, centroids, distances, and a table of all points to that centroid for each level of the grouping variable

  group_data <- sapply(
    names(grouped_points),
    function(name) {
      points <- grouped_points[[name]]
      centroid <- group_centroids[[name]]

      distances <- apply(points, 1, function(point) {
        stats::dist(rbind(point, centroid), method = "euclidean")
      })

      list(
        points = points,
        centroid = centroid,
        distances = distances,
        group = name,
        anova_data = data.frame(
          group = name,
          sample = names(distances),
          distance = distances
        )
      )
    },
    simplify = FALSE,
    USE.NAMES = TRUE
  )

  anova_data <- Reduce(
    rbind,
    lapply(group_data, function(x) {
      x$anova_data
    })
  )
  anova_formula <- stats::reformulate(
    intercept = TRUE,
    response = "distance",
    termlabels = "group"
  )
  anova_f_value <- stats::anova(stats::lm(
    anova_formula,
    data = anova_data
  ))$`F value`[[1]]

  f_value_null_distribution <- sapply(
    seq_len(permutation_count),
    function(i) {
      stats::anova(stats::lm(
        anova_formula,
        data = permute_column(anova_data, "group")
      ))$`F value`[[1]]
    }
  )

  list(
    ordination = ordination,
    group_data = group_data,
    f_value = anova_f_value,
    f_value_null_distribution = f_value_null_distribution
  )
}
