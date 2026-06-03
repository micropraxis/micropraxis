#' Get `data_type` from an object
#' @param x An object
#' @return The `data_type` of the object
#' @export
data_type <- function(x) UseMethod("data_type")

#' @rdname data_type
#' @export
data_type.micropraxis_mpd <- function(x) x$state$data_type

#' @rdname data_type
#' @export
data_type.micropraxis_state <- function(x) x$data_type

#' @rdname data_type
#' @export
data_type.micropraxis_community_estimates <- function(x) x$data_type


#' @rdname data_type
#' @export
`data_type<-` <- function(x, value) UseMethod("data_type<-")

# TODO: for the setters, don't let users pass in invalid values

#' @rdname data_type
#' @export
`data_type<-.micropraxis_mpd` <- function(x, value) {
  x$state$data_type <- value
  x
}

#' @rdname data_type
#' @export
`data_type<-.micropraxis_state` <- function(x, value) {
  x$data_type <- value
  x
}


#' @rdname data_type
#' @export
`data_type<-.micropraxis_community_estimates` <- function(x, value) {
  x$data_type <- value
  x
}


# Throws state error if x$state$data_type is not in `allowed`.
# Throws internal_error if x$state$data_type is NULL, which indicates
# the mpd was constructed without state initialisation.
assert_data_type <- function(x, allowed, call) {
  current <- data_type(x)

  if (is.null(current)) {
    stop_internal(
      sprintf(
        "data_type is NULL in '%s'; this is a bug in the package",
        call
      )
    )
  }

  if (!current %in% allowed) {
    stop_state(
      message = sprintf(
        "cannot apply '%s': data_type is '%s', expected %s",
        call,
        current,
        paste(sprintf("'%s'", allowed), collapse = " or ")
      ),
      current = current,
      expected = allowed,
      call = call
    )
  }

  invisible(NULL)
}
