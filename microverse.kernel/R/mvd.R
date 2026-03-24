# Internal constructor (no validation)
new_mvd <- function(counts, metadata, state, provenance) {
  structure(
    list(
      counts = counts,
      metadata = metadata,
      state = state,
      provenance = provenance
    ),
    class = c("mvd", "microverse")
  )
}

# Validator
validate_mvd <- function(x) {
  # TODO: actual validation

  x
}

#' Constructor for `mvd` objects.
#'
#' @export
#'
mvd <- function(counts, metadata, state = list(), provenance = list()) {
  tmp <- new_mvd(counts, metadata, state, provenance)
  validate_mvd(tmp)
}
