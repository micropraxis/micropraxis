# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

#' Create a new provenance object
#'
#' @export
#'
new_provenance <- function() {
  structure(list(), class = c("micropraxis_provenance", "micropraxis"))
}


#' Extract or replace provenance metadata
#' @param x An object from which to extract provenance.
#' @return A list of provenance metadata.
#' @export
provenance <- function(x) UseMethod("provenance")

#' @rdname provenance
#' @export
provenance.default <- function(x) {
  stop_dispatch(
    generic = "provenance",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}

# TODO: not all provenance impls live here

#' @rdname provenance
#' @export
provenance.micropraxis_linda <- function(x) {
  x$provenance
}

#' @rdname provenance
#' @export
provenance.micropraxis_permanova <- function(x) {
  x$provenance
}

#' @rdname provenance
#' @export
provenance.micropraxis_permdisp <- function(x) {
  x$provenance
}


#' @rdname provenance
#' @export
provenance.micropraxis_phis_proportionality <- function(x) {
  x$provenance
}

#' @rdname provenance
#' @export
provenance.micropraxis_symmetric_dissimilarity <- function(x) {
  x$provenance
}


#' @rdname provenance
#' @param value A replacement provenance list.
#' @export
`provenance<-` <- function(x, value) UseMethod("provenance<-")

#' @rdname provenance
#' @export
`provenance<-.default` <- function(x, value) {
  stop_dispatch(
    generic = "provenance<-",
    actual_class = class(x),
    call = sys.call(-1L)
  )
}


#' Add a step to the provenance
#'
#' @param x An object with a `provenance` field.
#' @param step A character string representing the step name.
#' @param args A list of arguments for the step.
#' @param call The call that generated this step.
#'
#' @export
#'
add_step <- function(x, step, args, call) UseMethod("add_step")

#' @rdname add_step
#' @export
add_step.default <- function(x, step, args, call) {
  stop_dispatch(
    generic = "add_step",
    actual_class = class(x),
    call = call
  )
}

#' @rdname add_step
#' @export
add_step.micropraxis_mpd <- function(x, step, args, call) {
  do_add_step(x, step, args, call)
}

#' @rdname add_step
#' @export
add_step.micropraxis_dirichlet_community_estimates <- function(
  x,
  step,
  args,
  call
) {
  do_add_step(x, step, args, call)
}

#' @rdname add_step
#' @export
add_step.micropraxis_divnet_community_estimates <- function(
  x,
  step,
  args,
  call
) {
  do_add_step(x, step, args, call)
}

# Return a copy of `x` with the added step. Doesn't modify x.
do_add_step <- function(x, step, args, call) {
  if (utils::hasName(x, name = "provenance")) {
    x$provenance <- append_step(
      x$provenance,
      step = step,
      args = args,
      call = call
    )
  } else {
    x$provenance <- append_step(
      new_provenance(),
      step = step,
      args = args,
      call = call
    )
  }

  x
}

#' Append a step to the provenance
#'
#' @param provenance A `micropraxis_provenance` object.
#' @param step A character string representing the step name.
#' @param args A list of arguments for the step.
#' @param call The call that generated this step.
#'
#' @rdname append_step
#' @export
append_step <- function(provenance, step, args, call) {
  UseMethod("append_step")
}


#' @rdname append_step
#' @export
append_step.default <- function(provenance, step, args, call) {
  stop_dispatch(
    generic = "append_step",
    actual_class = class(provenance),
    call = call
  )
}

#' @rdname append_step
#' @export
append_step.micropraxis_provenance <- function(provenance, step, args, call) {
  structure(
    append(provenance, list(list(step = step, args = args, call = call))),
    class = class(provenance)
  )
}
