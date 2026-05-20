group_features_by_taxonomy <- function(x, level) {
  assert_data_type(x, allowed = "counts", call = "group_features_by_taxonomy")

  refute_features_grouped_by_taxonomy(
    x$state,
    call = "group_features_by_taxonomy"
  )

  taxonomy_level_names <- colnames(x$taxonomy)

  if (is.null(level)) {
    stop_assertion("`level` must not be NULL")
  }

  if (is.na(level)) {
    stop_assertion("`level` must not be NA")
  }

  if (level %not_in% taxonomy_level_names) {
    stop_assertion("`level` must be present in the taxonomy")
  }

  new_x <- x
  new_x$provenance <- x$provenance |>
    append_step(step = "group_features_by_taxonomy", args = list(level = level))
  # TODO: This is a good example of why it would be nice to have setters....
  new_x$state$features_grouped_by_taxonomy_level <- level

  new_x
}
