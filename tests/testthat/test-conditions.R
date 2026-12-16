# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("messages", {
  test_that("message_micropraxis signals micropraxis_message", {
    expect_message(
      message_micropraxis("heads up"),
      class = "micropraxis_message"
    )
  })

  test_that("micropraxis_message is catchable as message", {
    expect_message(message_micropraxis("heads up"), class = "message")
  })

  describe("class hierarchy", {
    test_that("new_micropraxis_message produces correct class hierarchy", {
      w <- new_micropraxis_message("something looks off")

      expect_s3_class(w, "micropraxis_message")
      expect_s3_class(w, "message")
      expect_s3_class(w, "condition")
      expect_false(inherits(w, "micropraxis"))
      expect_identical(
        class(w),
        c("micropraxis_message", "message", "condition")
      )
    })
  })

  describe("structured fields", {
    test_that("new_micropraxis_message carries context field", {
      ctx <- list(fn = "replace_zeros", slot = "counts")
      w <- new_micropraxis_message("something looks off", context = ctx)

      expect_identical(w$context, ctx)
    })

    test_that("new_micropraxis_message context defaults to NULL", {
      w <- new_micropraxis_message("something looks off")

      expect_null(w$context)
    })

    test_that("new_micropraxis_message ends its message field with a newline", {
      w <- new_micropraxis_message("something looks off")

      expect_identical(w$message, "something looks off\n")
    })
  })
})

describe("warnings", {
  test_that("warn_micropraxis signals micropraxis_warning", {
    expect_warning(warn_micropraxis("heads up"), class = "micropraxis_warning")
  })

  test_that("micropraxis_warning is catchable as warning", {
    expect_warning(warn_micropraxis("heads up"), class = "warning")
  })

  describe("class hierarchy", {
    test_that("new_micropraxis_warning produces correct class hierarchy", {
      w <- new_micropraxis_warning("something looks off")

      expect_s3_class(w, "micropraxis_warning")
      expect_s3_class(w, "warning")
      expect_s3_class(w, "condition")
      expect_false(inherits(w, "micropraxis"))
      expect_identical(
        class(w),
        c("micropraxis_warning", "warning", "condition")
      )
    })
  })

  describe("structured fields", {
    test_that("new_micropraxis_warning carries context field", {
      ctx <- list(fn = "replace_zeros", slot = "counts")
      w <- new_micropraxis_warning("something looks off", context = ctx)

      expect_identical(w$context, ctx)
    })

    test_that("new_micropraxis_warning context defaults to NULL", {
      w <- new_micropraxis_warning("something looks off")

      expect_null(w$context)
    })

    test_that("new_micropraxis_warning carries message field", {
      w <- new_micropraxis_warning("something looks off")

      expect_identical(w$message, "something looks off")
    })
  })
})


describe("errors", {
  describe("class hierarchy", {
    test_that("new_argument_error produces correct class hierarchy", {
      e <- new_argument_error("bad arg")

      expect_s3_class(e, "micropraxis_argument_error")
      expect_s3_class(e, "micropraxis_error")
      expect_s3_class(e, "error")
      expect_s3_class(e, "condition")
      expect_false(inherits(e, "micropraxis"))
      expect_identical(
        class(e),
        c(
          "micropraxis_argument_error",
          "micropraxis_error",
          "error",
          "condition"
        )
      )
    })

    test_that("new_data_error produces correct class hierarchy", {
      e <- new_data_error("no result for these data")

      expect_s3_class(e, "micropraxis_data_error")
      expect_s3_class(e, "micropraxis_error")
      expect_false(inherits(e, "micropraxis"))
      expect_identical(
        class(e),
        c(
          "micropraxis_data_error",
          "micropraxis_error",
          "error",
          "condition"
        )
      )
    })

    test_that("new_state_error produces correct class hierarchy", {
      e <- new_state_error("wrong state", current = "counts", expected = "clr")

      expect_s3_class(e, "micropraxis_state_error")
      expect_s3_class(e, "micropraxis_error")
      expect_s3_class(e, "error")
      expect_s3_class(e, "condition")
      expect_false(inherits(e, "micropraxis"))
      expect_identical(
        class(e),
        c("micropraxis_state_error", "micropraxis_error", "error", "condition")
      )
    })

    test_that("new_version_error produces correct class hierarchy", {
      e <- new_version_error(
        "wrong version",
        object_version = 1L,
        current_version = 2L
      )

      expect_s3_class(e, "micropraxis_version_error")
      expect_s3_class(e, "micropraxis_error")
      expect_s3_class(e, "error")
      expect_s3_class(e, "condition")
      expect_false(inherits(e, "micropraxis"))
      expect_identical(
        class(e),
        c(
          "micropraxis_version_error",
          "micropraxis_error",
          "error",
          "condition"
        )
      )
    })

    test_that("new_internal_error produces correct class hierarchy", {
      e <- new_internal_error("invariant violated")

      expect_s3_class(e, "micropraxis_internal_error")
      expect_s3_class(e, "micropraxis_error")
      expect_s3_class(e, "error")
      expect_s3_class(e, "condition")
      expect_false(inherits(e, "micropraxis"))
      expect_identical(
        class(e),
        c(
          "micropraxis_internal_error",
          "micropraxis_error",
          "error",
          "condition"
        )
      )
    })

    test_that("new_dispatch_error produces correct class hierarchy", {
      e <- new_dispatch_error("bad type", generic = "foo", actual_class = "bar")

      expect_s3_class(e, "micropraxis_dispatch_error")
      expect_s3_class(e, "micropraxis_error")
      expect_s3_class(e, "error")
      expect_s3_class(e, "condition")
      expect_false(inherits(e, "micropraxis"))
      expect_identical(
        class(e),
        c(
          "micropraxis_dispatch_error",
          "micropraxis_error",
          "error",
          "condition"
        )
      )
    })
  })

  describe("structured fields", {
    test_that("new_state_error carries current and expected fields", {
      e <- new_state_error(
        "wrong state",
        current = "counts",
        expected = c("clr", "relative_abundance")
      )

      expect_identical(e$current, "counts")
      expect_identical(e$expected, c("clr", "relative_abundance"))
    })

    test_that("new_version_error carries object and current versions", {
      e <- new_version_error(
        "wrong version",
        object_version = 1L,
        current_version = 2L
      )

      expect_identical(e$object_version, 1L)
      expect_identical(e$current_version, 2L)
    })

    test_that("new_internal_error carries context field", {
      ctx <- list(fn = "audit_dataset", slot = "counts")
      e <- new_internal_error("invariant violated", context = ctx)

      expect_identical(e$context, ctx)
    })

    test_that("new_dispatch_error carries generic and actual_class fields", {
      e <- new_dispatch_error(
        "bad type",
        generic = "aitchison_distance",
        actual_class = c("micropraxis_dataset", "micropraxis")
      )

      expect_identical(e$generic, "aitchison_distance")
      expect_identical(e$actual_class, c("micropraxis_dataset", "micropraxis"))
    })
  })

  describe("stop wrappers throw the correct class", {
    test_that("stop_argument throws argument_error", {
      expect_error(stop_argument("bad"), class = "micropraxis_argument_error")
    })

    test_that("stop_data throws data_error", {
      expect_error(stop_data("no result"), class = "micropraxis_data_error")
    })

    test_that("stop_state throws state_error", {
      expect_error(
        stop_state("wrong state", current = "counts", expected = "clr"),
        class = "micropraxis_state_error"
      )
    })

    test_that("stop_version throws version_error", {
      expect_error(
        stop_version(
          "wrong version",
          object_version = 1L,
          current_version = 2L
        ),
        class = "micropraxis_version_error"
      )
    })

    test_that("stop_internal throws internal_error", {
      expect_error(stop_internal("bug"), class = "micropraxis_internal_error")
    })

    test_that("stop_dispatch throws dispatch_error", {
      expect_error(
        stop_dispatch("foo", "bar"),
        class = "micropraxis_dispatch_error"
      )
    })

    test_that("stop_dispatch message names the generic and class", {
      expect_error(
        stop_dispatch(
          "aitchison_distance",
          c("micropraxis_dataset", "micropraxis")
        ),
        regexp = "`aitchison_distance\\(\\)`.*micropraxis_dataset, micropraxis",
        class = "micropraxis_dispatch_error"
      )
    })
  })

  describe("all errors are catchable as micropraxis_error", {
    test_that("argument_error is catchable as micropraxis_error", {
      expect_error(stop_argument("bad"), class = "micropraxis_error")
    })

    test_that("data_error is catchable as micropraxis_error", {
      expect_error(stop_data("no result"), class = "micropraxis_error")
    })

    test_that("state_error is catchable as micropraxis_error", {
      expect_error(
        stop_state("wrong state", current = "a", expected = "b"),
        class = "micropraxis_error"
      )
    })

    test_that("version_error is catchable as micropraxis_error", {
      expect_error(
        stop_version(
          "wrong version",
          object_version = 1L,
          current_version = 2L
        ),
        class = "micropraxis_error"
      )
    })

    test_that("internal_error is catchable as micropraxis_error", {
      expect_error(stop_internal("bug"), class = "micropraxis_error")
    })

    test_that("dispatch_error is catchable as micropraxis_error", {
      expect_error(stop_dispatch("foo", "bar"), class = "micropraxis_error")
    })
  })
})
