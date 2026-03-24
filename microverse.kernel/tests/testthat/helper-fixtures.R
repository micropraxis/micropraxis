#' Create count data for tests (3 features, 2 samples)
#'
test_counts <- function() {
  # TODO: need to decide about matrix vs dataframe internally
  matrix(
    c(10L, 0L, 5L, 3L, 8L, 1L),
    nrow = 2,
    dimnames = list(
      c("sample_1", "sample_2"),
      c("asv_1", "asv_2", "asv_3")
    )
  )
}

#' Create metadata for tests (2 samples, 1 grouping variable)
#'
test_metadata <- function() {
  data.frame(
    sample = c("sample_1", "sample_2"),
    group = c("control", "treatment"),
    row.names = c("sample_1", "sample_2")
  )
}
