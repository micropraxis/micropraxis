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
permanova.micropraxis_community_estimates <- function(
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

  if (method(x) == "divnet") {
    main_permanova_result <- do_permanova(
      sample_distances = stats::dist(
        community_estimate(x),
        method = "euclidean"
      ),
      metadata = metadata,
      grouping_variable = grouping_variable
    )

    # These are the f_null values aggregated across all replicates
    f_null <- replicates(x) |>
      lapply(function(replicate) {
        sample_distances <- replicate |>
          stats::dist(method = "euclidean")

        sapply(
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
      })

    p_value <- (sum(f_null >= main_permanova_result$f_value) + 1) /
      (permutation_count + 1)

    # TODO: some of these fields only make sense in the Dirichlet version.
    list(
      f_value = main_permanova_result$f_value,
      # TODO: this field will disappear once divnet and dirichlet are their own classes
      f_value_variance = NULL,
      # TODO: this field will disappear once divnet and dirichlet are their own classes
      replicate_f_values = NULL,
      f_values_null_distribution = f_null,
      p_value = p_value
    )
  } else if (method(x) == "dirichlet") {
    # In this setting, we ignore the community estimate and only work on the
    # replicates.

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

    f_value_mean <- mean(replicate_f_values)

    list(
      f_value = f_value_mean,
      f_value_variance = stats::var(replicate_f_values),
      replicate_f_values = replicate_f_values,
      f_values_null_distribution = f_null,
      p_value = sum(f_null >= f_value_mean) / length(f_null)
    )
  } else {
    stop_assertion(
      message = paste0(
        "permanova only works on community_estimates objects with methods divnet or dirichlet. Got: ",
        method(x)
      ),
      call = "permanova.micropraxis_community_estimates"
    )
  }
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
