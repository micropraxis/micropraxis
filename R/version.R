# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# The running package's version, e.g. "1.3.1.9000". This is the only place the
# version is read, so tests can fake another version by mocking this function.
# It is read from the loaded namespace, not from disk with packageVersion(), so
# it matches the running code even after a reinstall in the same session.
micropraxis_version <- function() {
  unname(getNamespaceVersion("micropraxis"))
}

micropraxis_major_version <- function() {
  package_version(micropraxis_version())$major
}

# Objects without a stamp were created before stamping was added, during 1.0.0
# development, so they are treated as major 0.
object_major_version <- function(x) {
  version <- attr(x, "micropraxis_major_version", exact = TRUE)
  if (is.null(version)) 0L else version
}

# Stops with a version error when `x` was created by a different major version.
check_object_version <- function(x, call = NULL) {
  object_version <- object_major_version(x)
  current_version <- micropraxis_major_version()

  if (object_version != current_version) {
    stop_version(
      message = version_error_message(object_version, current_version),
      object_version = object_version,
      current_version = current_version,
      call = call
    )
  }

  invisible(x)
}

# For objects the running code just built. Every constructor stamps through
# new_micropraxis_object(), so a missing or different stamp means a constructor
# bypassed it: a package bug, not a user error.
audit_object_version <- function(x) {
  object_version <- attr(x, "micropraxis_major_version", exact = TRUE)
  current_version <- micropraxis_major_version()

  if (!identical(object_version, current_version)) {
    stop_internal(
      "Object is not stamped with the running major version.",
      context = list(
        object_version = object_version,
        current_version = current_version
      )
    )
  }

  invisible(x)
}

# Rebuilding works in both directions, but the way to keep using the object
# differs: an object from an older major needs that older major reinstalled,
# while one from a newer major needs micropraxis updated.
#
# read_provenance() passes suggest_read_provenance = FALSE when it can't read
# the provenance either, so the message doesn't send the user back to it.
version_error_message <- function(
  object_version,
  current_version,
  suggest_read_provenance = TRUE
) {
  installed_version <- micropraxis_version()

  keep_using <- if (object_version < current_version) {
    sprintf("install the latest micropraxis %d.x", object_version)
  } else {
    sprintf("update micropraxis to the latest %d.x", object_version)
  }

  closing_bullets <- if (suggest_read_provenance) {
    paste0(
      "* To see the steps that created it, use `read_provenance()`.\n",
      sprintf("* To keep using it, %s.", keep_using)
    )
  } else {
    sprintf("* To keep using it, or to see its provenance, %s.", keep_using)
  }

  paste0(
    sprintf("This object was created by micropraxis %d.x, ", object_version),
    sprintf("but micropraxis %s is installed. ", installed_version),
    "Objects can't be used across major versions.\n",
    sprintf(
      "* To rebuild it, rerun the code that created it with micropraxis %s.\n",
      installed_version
    ),
    closing_bullets
  )
}
