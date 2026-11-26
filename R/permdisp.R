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
  new_micropraxis_object(
    list(
      ordination = ordination,
      centroids = centroids,
      group_distances = group_distances,
      f_value = f_value,
      f_values_null_distribution = f_values_null_distribution,
      p_value = p_value,
      provenance = provenance
    ),
    class = "micropraxis_permdisp"
  )
}


#' PERMDISP: Test for Homogeneity of Multivariate Groups Disperisons
#'
#' @param x An object
#'
#' @param grouping_variable The name of the sample data column whose levels
#'   define the groups. It needs at least two levels, each with at least three
#'   samples.
#'
#' @param permutation_count The number of permutations to use
#'
#' @param ordination_max_dimensions The maximum number of principal
#'   coordinate axes to keep in the ordination. Values above the number of
#'   samples minus one are reduced to that.
#'
#' @section Validation:
#' The distance-based test for homogeneity of multivariate dispersions is
#' described and evaluated by simulation in Anderson (2006). This
#' implementation follows scikit-bio's (Aton et al. 2026), with two differences
#' in defaults. It measures dispersion around group centroids, which matches
#' scikit-bio's `test = "centroid"`; scikit-bio defaults to the spatial median
#' (`test = "median"`). And scikit-bio keeps 10 ordination axes by default
#' (`dimensions = 10`), while `ordination_max_dimensions` has no default.
#'
#' @references Anderson, Marti J. 2006. “Distance-Based Tests for Homogeneity of
#' Multivariate Dispersions.” Biometrics 62 (1): 245–53.
#'
#' Aton, Matthew, Daniel McDonald, Jorge Cañardo Alastuey, et al. 2026.
#' “Scikit-Bio: A Fundamental Python Library for Biological Omic Data Analysis.”
#' Nature Methods 23 (2): 274–76.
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
permdisp.micropraxis_dataset <- function(
  x,
  grouping_variable,
  permutation_count,
  ordination_max_dimensions
) {
  validate_dataset(x)

  assert_data_type(x, allowed = "clr", call = "permdisp")

  sample_count <- nrow(counts(x))

  # There must be at least two levels in the grouping variable
  unique_levels_in_grouping_variable <- sample_data(x)[, grouping_variable] |>
    unique()
  if (length(unique_levels_in_grouping_variable) < 2) {
    stop_assertion("permdisp needs at least 2 levels in the grouping variable")
  }

  # There must be at least three samples with each level of the grouping
  # variable. Two samples are always the same distance from their centroid
  # (half the distance between them), so a group of two has no spread, in the
  # data or in any permutation.
  sample_count_per_grouping_level <- sample_data(x)[, grouping_variable] |>
    table()
  if (any(sample_count_per_grouping_level < 3)) {
    bad_levels <- names(sample_count_per_grouping_level[
      sample_count_per_grouping_level < 3
    ]) |>
      paste(collapse = ", ")

    msg <- paste0(
      "Each level of the grouping variable must have at least three samples. These didn't: ",
      bad_levels,
      collapse = ""
    )
    stop_assertion(msg)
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

  distances <- permdisp_info$distances
  groups <- permdisp_info$groups

  # Rows are grouped by level, with the levels in the order split() gives them,
  # as in the centroids. order() is stable, so samples within a level keep their
  # order.
  group_distances_table <- data.frame(
    group = as.character(groups),
    sample = names(distances),
    distance = distances
  )[order(factor(groups)), , drop = FALSE]

  dimension_names <- paste0("PC", seq_len(ncol(points)))

  f_null <- permdisp_info$f_value_null_distribution

  f_value <- permdisp_info$f_value

  p_value <- do_p_value(f_value, f_null)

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

# Each sample's distance to the centroid of its own group, named by sample.
distances_to_group_centroids <- function(points, groups) {
  # Row i is the centroid of sample i's group: ave() replaces each value on an
  # axis with the mean of that axis over the sample's group.
  own_group_centroids <- apply(points, 2, stats::ave, groups)

  sqrt(rowSums((points - own_group_centroids)^2))
}

# The permdisp test statistic: the one-way ANOVA F of each point's distance to
# the centroid of its group.
#
# Permutations pass shuffled `groups`, so the centroids and distances are
# recomputed from the shuffled labels, as in scikit-bio. Computing the
# distances once and shuffling only their labels would leave each sample with
# its distance to the centroid of a group it no longer belongs to, which is not
# a draw from the null distribution.
dispersion_f_value <- function(points, groups) {
  distances <- distances_to_group_centroids(points, groups)

  # A one-way ANOVA F of the distances across groups
  # (i.e., permdisp: Anderson 2006)
  stats::anova(stats::lm(distances ~ factor(groups)))$`F value`[[1]]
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

  points <- ordination$points
  groups <- sample_data[rownames(points), grouping_variable]

  anova_f_value <- dispersion_f_value(points, groups)

  f_value_null_distribution <- vapply(
    seq_len(permutation_count),
    function(i) dispersion_f_value(points, sample(groups)),
    FUN.VALUE = numeric(1L)
  )

  list(
    ordination = ordination,
    groups = groups,
    distances = distances_to_group_centroids(points, groups),
    f_value = anova_f_value,
    f_value_null_distribution = f_value_null_distribution
  )
}
