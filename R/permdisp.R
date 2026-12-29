# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# Internal `permdisp` object constructor. Does no validation.
new_permdisp <- function(
  sample_scores,
  centroids,
  group_distances,
  f_value,
  f_value_null_distribution,
  p_value,
  provenance
) {
  new_micropraxis_object(
    list(
      sample_scores = sample_scores,
      centroids = centroids,
      group_distances = group_distances,
      f_value = f_value,
      f_value_null_distribution = f_value_null_distribution,
      p_value = p_value
    ),
    class = "micropraxis_permdisp",
    attributes = list(micropraxis_provenance = provenance)
  )
}

# Called at the end of permdisp() to verify the package produced a well-formed
# object. Throws internal_error on failure.
audit_permdisp <- function(x) {
  audit_object_version(x)
}


#' PERMDISP: Test for Homogeneity of Multivariate Groups Dispersions
#'
#' @param x An object
#'
#' @param grouping_variable The name of the sample data column whose levels
#'   define the groups. It must have no `NA` values (remove or impute them
#'   first), and needs at least two levels, each with at least three samples.
#'
#' @param permutation_count The number of permutations to use, a whole number
#'   of at least 1.
#'
#' @param ordination_maximum_dimensions The maximum number of principal
#'   coordinate axes to keep in the ordination, a whole number of at least 1.
#'   Values above the number of samples minus one are reduced to that. Axes the
#'   data do not span, whose eigenvalues are zero, are dropped, so the
#'   ordination can have fewer axes than this. For CLR data, that happens when
#'   it exceeds the number of features minus one. Dropping them does not change
#'   the result.
#'
#' @return A `micropraxis_permdisp` object (see [micropraxis_classes]), a list
#'   with these fields:
#'   \describe{
#'     \item{`sample_scores`}{A numeric matrix of the principal coordinates of
#'       the samples, with one row per sample and one column per kept axis.
#'       Row names are the sample IDs and column names `pc1`, `pc2`, and so
#'       on.}
#'     \item{`centroids`}{A numeric matrix of the centroid of each group in
#'       the ordination, with one row per level of `grouping_variable`, named
#'       by level, and the same columns as `sample_scores`.}
#'     \item{`group_distances`}{A data frame with one row per sample and the
#'       columns `group` (character, the sample's level of
#'       `grouping_variable`) and `distance` (numeric, the sample's distance to
#'       its group's centroid). Row names are the sample IDs, in the same order
#'       as the rows of `sample_scores`.}
#'     \item{`f_value`}{The F statistic comparing the groups' distances to
#'       their centroids, a single number.}
#'     \item{`f_value_null_distribution`}{A numeric vector of the F
#'       statistics with the grouping permuted, one per permutation.}
#'     \item{`p_value`}{The permutation p-value, a single number: the share of
#'       the observed and permuted statistics that are at least `f_value`,
#'       `(sum(f_value_null_distribution >= f_value) + 1) /
#'       (permutation_count + 1)`.}
#'   }
#'   The provenance is available with [provenance()].
#'
#' @section Validation:
#' The distance-based test for homogeneity of multivariate dispersions is
#' described and evaluated by simulation in Anderson (2006). This
#' implementation follows scikit-bio's (Aton et al. 2026), with two differences
#' in defaults. It measures dispersion around group centroids, which matches
#' scikit-bio's `test = "centroid"`; scikit-bio defaults to the spatial median
#' (`test = "median"`). And scikit-bio keeps 10 ordination axes by default
#' (`dimensions = 10`), while `ordination_maximum_dimensions` has no default.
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
  ordination_maximum_dimensions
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
  ordination_maximum_dimensions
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
  ordination_maximum_dimensions
) {
  user_call <- sys.call(-1L)

  validate_dataset(x, call = user_call)

  assert_data_type(x, allowed = "clr", call = user_call)

  # Rejecting NA here also keeps the level checks below consistent: unique()
  # counts NA as a level, while table() and split() drop it.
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

  # Checked before the reduction to the sample count below, since min() would
  # pass NA through, and a value below 1 would reach the internal error in
  # do_cmdscale(), which reports a package bug rather than a bad argument.
  assert_whole_number_at_least_one(
    ordination_maximum_dimensions,
    argument = "ordination_maximum_dimensions",
    call = user_call
  )

  sample_count <- nrow(x$counts)

  # There must be at least two levels in the grouping variable
  unique_levels_in_grouping_variable <- x$sample_data[, grouping_variable] |>
    unique()
  if (length(unique_levels_in_grouping_variable) < 2) {
    stop_argument(
      "permdisp needs at least 2 levels in the grouping variable",
      call = user_call
    )
  }

  # There must be at least three samples with each level of the grouping
  # variable. Two samples are always the same distance from their centroid
  # (half the distance between them), so a group of two has no spread, in the
  # data or in any permutation.
  #
  # factor() drops factor levels no sample has, which table() would otherwise
  # report as levels with zero samples.
  sample_count_per_grouping_level <- x$sample_data[, grouping_variable] |>
    factor() |>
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
    stop_argument(msg, call = user_call)
  }

  # Adjust the `k` param for cmdscale
  ordination_maximum_dimensions <- min(
    ordination_maximum_dimensions,
    sample_count - 1
  )

  permdisp_info <- do_permdisp(
    counts = x$counts,
    sample_data = x$sample_data,
    grouping_variable = grouping_variable,
    permutation_count = permutation_count,
    ordination_maximum_dimensions = ordination_maximum_dimensions,
    call = user_call
  )

  points <- permdisp_info$ordination$points

  group_centroids <- split_by_variable(
    points,
    metadata = x$sample_data,
    variable = grouping_variable
  ) |>
    lapply(centroid)

  # Gives group levels as rows and the "point" axes as columns. rbind() rather
  # than simplify2array(), which returns a vector, not a matrix, when the
  # ordination has a single axis.
  centroids <- do.call(rbind, group_centroids)

  distances <- permdisp_info$distances
  groups <- permdisp_info$groups

  # The distances are computed row by row from the points, so their names, and
  # these rows, are in the order of the rows of sample_scores.
  group_distances_table <- data.frame(
    group = as.character(groups),
    distance = unname(distances),
    row.names = names(distances)
  )

  dimension_names <- paste0("pc", seq_len(ncol(points)))

  f_null <- permdisp_info$f_value_null_distribution

  f_value <- permdisp_info$f_value

  p_value <- do_p_value(f_value, f_null)

  permdisp_result <- new_permdisp(
    sample_scores = points |> `colnames<-`(dimension_names),
    centroids = centroids |> `colnames<-`(dimension_names),
    group_distances = group_distances_table,
    f_value = f_value,
    f_value_null_distribution = f_null,
    p_value = p_value,
    provenance = provenance(x) |>
      append_step(
        step = "permdisp",
        arguments = list(
          grouping_variable = grouping_variable,
          permutation_count = permutation_count,
          ordination_maximum_dimensions = ordination_maximum_dimensions
        ),
        call = match.call()
      )
  )

  audit_permdisp(permdisp_result)

  permdisp_result
}

# `call` is the user's call to permdisp(), which the conditions name.
do_cmdscale <- function(distances, max_dimensions, call) {
  observation_count <- attr(distances, "Size")

  if (max_dimensions > observation_count) {
    stop_internal("max_dimensions must be <= observation_count", call = call)
  }

  if (max_dimensions < 1) {
    stop_internal("max_dimensions must be >= 1", call = call)
  }

  # cmdscale() drops the axes whose eigenvalue is not positive and warns that it
  # did. With these arguments that is its only warning, and it would also fire
  # for eigenvalues that are zero up to rounding error, so it is suppressed and
  # the eigenvalues are checked below instead.
  result <- suppressWarnings(
    stats::cmdscale(distances, k = max_dimensions, eig = TRUE)
  )

  eigen_values <- result$eig[seq_len(max_dimensions)]

  # This is our assumption of how cmdscale should treat the eigenvalues
  if (!isTRUE(all.equal(sort(eigen_values, decreasing = TRUE), eigen_values))) {
    stop_internal("expected eigen values to be sorted", call = call)
  }

  # Eigenvalues this small relative to the largest are zero up to rounding
  # error, and may come out slightly negative depending on the platform. They
  # occur whenever max_dimensions exceeds the number of dimensions the data
  # span, e.g., the number of features minus one for CLR data.
  #
  # sqrt(.Machine$double.eps), about 1.5e-8, is the relative tolerance that
  # all.equal() uses by default.
  tolerance <- sqrt(.Machine$double.eps) * max(abs(result$eig))

  # Checks every eigenvalue, not only the kept ones: the distances are not
  # Euclidean however many axes are kept.
  if (any(result$eig < -tolerance)) {
    warn_micropraxis(
      paste(
        "Some eigenvalues were negative, which happens when the distances are",
        "not Euclidean. Their axes are not used in the ordination."
      ),
      call = call
    )
  }

  # Sorted decreasing, so the axes to keep come first.
  #
  # No positive eigenvalue means the distances between samples are all zero,
  # up to rounding error, so there is no ordination to measure dispersion in.
  axis_count <- sum(eigen_values > tolerance)
  if (axis_count == 0) {
    stop_data(
      paste(
        "the ordination has no axes because the samples do not differ",
        "(no eigenvalues were positive), so there is no dispersion to test"
      ),
      call = call
    )
  }

  result$points <- result$points[, seq_len(axis_count), drop = FALSE]
  result$eig <- eigen_values[seq_len(axis_count)]

  result
}


permute_column <- function(data_frame, column) {
  result <- data_frame
  result[, column] <- sample(result[, column])
  result
}

# Returns a list with one element per level of the grouping variable that exists
# in the data.
#
# Names of the resulting list are the unique levels of the grouping variable
# present in the data.
split_by_variable <- function(data, metadata, variable) {
  if (!is.data.frame(metadata)) {
    stop_internal("metadata should be a data.frame")
  }

  if (any(rownames(data) %not_in% rownames(metadata))) {
    stop_internal("Sample IDs in data do not match sample IDs in metadata")
  }

  if (variable %not_in% colnames(metadata)) {
    stop_internal("Grouping variable not found in metadata")
  }

  # drop = TRUE leaves out factor levels no sample has, e.g., after
  # select_samples(). Kept, each would be an empty group, counted as a group by
  # permanova and with a NaN sum of squares.
  split(as.data.frame(data), metadata[rownames(data), variable], drop = TRUE)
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
  anova_data <- data.frame(
    distance = distances_to_group_centroids(points, groups),
    group = factor(groups)
  )
  # The formula names columns of anova_data rather than local variables, so it
  # does not depend on the environment the formula captures.
  anova_formula <- stats::reformulate(
    intercept = TRUE,
    response = "distance",
    termlabels = "group"
  )

  # A one-way ANOVA F of the distances across groups
  # (i.e., permdisp: Anderson 2006)
  stats::anova(stats::lm(anova_formula, data = anova_data))$`F value`[[1]]
}

do_permdisp <- function(
  counts,
  sample_data,
  grouping_variable,
  permutation_count,
  ordination_maximum_dimensions,
  call
) {
  distance <- stats::dist(counts, method = "euclidean")

  ordination <- do_cmdscale(
    distance,
    max_dimensions = ordination_maximum_dimensions,
    call = call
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
