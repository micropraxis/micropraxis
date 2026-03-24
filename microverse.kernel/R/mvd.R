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


add_step <- function(x, step, args = list()) {
  x$provenance <- append(
    x$provenance,
    list(list(step = step, args = args))
  )
  x
}

replace_zeros <- function(x, method, value) {
  # TODO: Check validaty of operation

  # TODO: Do the calculation

  x <- add_step(
    x,
    step = "replace_zeros",
    args = list(
      method = method,
      value = value
    )
  )

  # Return updated mvd object
  x
}

clr <- function(x) {
  x <- add_step(x, step = "clr")
  x
}
