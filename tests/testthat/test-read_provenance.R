# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

# The installed version is mocked so these tests, and the snapshots, don't
# change with each release. Objects from another major are made by building
# them under one mocked version and reading them under another.

describe("read_provenance()", {
  describe("when the object is from the running major", {
    # Builds a fresh object with the running code, so this also fails if the
    # running code writes provenance in a layout its reader can't read.
    it("returns one row per step with its name, call, and version", {
      local_mocked_bindings(micropraxis_version = function() "1.2.0")
      x <- micropraxis(counts = test_counts()) |>
        filter_features(where = c(TRUE, TRUE, FALSE))

      expect_identical(
        object = read_provenance(x),
        expected = data.frame(
          step = c("micropraxis", "filter_features"),
          call = c(
            "micropraxis(counts = test_counts())",
            "filter_features(where = c(TRUE, TRUE, FALSE))"
          ),
          version = c("1.2.0", "1.2.0")
        )
      )
    })

    it("does not warn", {
      local_mocked_bindings(micropraxis_version = function() "1.2.0")
      x <- micropraxis(counts = test_counts())

      expect_no_warning(read_provenance(x))
    })

    it("reads a provenance object as well as an object with provenance", {
      local_mocked_bindings(micropraxis_version = function() "1.2.0")
      x <- micropraxis(counts = test_counts()) |>
        filter_features(where = c(TRUE, TRUE, FALSE))

      expect_identical(
        object = read_provenance(provenance(x)),
        expected = read_provenance(x)
      )
    })

    it("stops with an assertion error when the object has no provenance", {
      local_mocked_bindings(micropraxis_version = function() "1.2.0")
      x <- micropraxis(counts = test_counts())

      expect_error(
        read_provenance(attr(x, "micropraxis_state", exact = TRUE)),
        class = "micropraxis_assertion_error"
      )
    })
  })

  describe("when the object is from another major with a known layout", {
    it("returns its steps and warns that they were read as best effort", {
      x <- with_mocked_bindings(
        micropraxis(counts = test_counts()) |>
          filter_features(where = c(TRUE, TRUE, FALSE)),
        micropraxis_version = function() "1.2.0"
      )
      local_mocked_bindings(micropraxis_version = function() "2.0.0")

      expect_snapshot(result <- read_provenance(x))
      expect_identical(
        object = result$step,
        expected = c("micropraxis", "filter_features")
      )
    })
  })

  describe("when the object is from a major without a known layout", {
    it("returns its steps as a best guess and warns that it is a guess", {
      local_mocked_bindings(micropraxis_version = function() "1.2.0")
      x <- micropraxis(counts = test_counts()) |>
        filter_features(where = c(TRUE, TRUE, FALSE))
      attr(x, "micropraxis_major_version") <- 3L

      expect_snapshot(result <- read_provenance(x))
      expect_identical(
        object = result$step,
        expected = c("micropraxis", "filter_features")
      )
    })

    it("stops with a version error when even the guess doesn't fit", {
      local_mocked_bindings(micropraxis_version = function() "1.2.0")
      x <- micropraxis(counts = test_counts())
      provenance <- structure(
        list(list(name = "micropraxis", expression = quote(micropraxis()))),
        class = c("micropraxis_provenance", "micropraxis"),
        micropraxis_major_version = 3L
      )

      error <- expect_error(
        read_provenance(provenance),
        class = "micropraxis_version_error"
      )

      expect_identical(object = error$object_version, expected = 3L)
      expect_identical(object = error$current_version, expected = 1L)
    })

    # The usual version error points to read_provenance(), which has just
    # failed, so this one points to the 3.x release instead.
    it("says to update micropraxis to see the provenance", {
      local_mocked_bindings(micropraxis_version = function() "1.2.0")
      provenance <- structure(
        list(list(name = "micropraxis", expression = quote(micropraxis()))),
        class = c("micropraxis_provenance", "micropraxis"),
        micropraxis_major_version = 3L
      )

      expect_snapshot(read_provenance(provenance), error = TRUE)
    })
  })

  # Objects from before per-step versions were recorded have none.
  it("gives NA for steps without a recorded version", {
    local_mocked_bindings(micropraxis_version = function() "1.2.0")
    provenance <- new_provenance() |>
      append_step(
        step = "micropraxis",
        arguments = list(),
        call = quote(micropraxis())
      )
    provenance[[1]]$version <- NULL

    expect_identical(
      object = read_provenance(provenance)$version,
      expected = NA_character_
    )
  })

  it("returns an empty table for provenance with no steps", {
    expect_identical(
      object = read_provenance(new_provenance()),
      expected = data.frame(
        step = character(0),
        call = character(0),
        version = character(0)
      )
    )
  })

  it("stops with a dispatch error on an object that isn't from micropraxis", {
    expect_error(
      read_provenance(1:3),
      class = "micropraxis_dispatch_error"
    )
  })
})

# Objects saved by each released major version, made by `just
# generate_provenance_fixture` and frozen from that major's release tag (for
# major 1, the 1.0.0 tag). The running version is
# mocked to the fixture's major so these check its reader, not the warning for
# other majors, which is tested above.
describe("read_provenance() on saved objects", {
  it("reads an object saved by micropraxis 1.x", {
    local_mocked_bindings(micropraxis_version = function() "1.0.0")
    x <- readRDS(test_path("fixtures", "provenance", "major_1.rds"))

    expect_identical(
      object = read_provenance(x),
      expected = data.frame(
        step = c("micropraxis", "filter_features", "shannon"),
        call = c(
          "micropraxis(counts = counts)",
          "filter_features(where = c(TRUE, TRUE, FALSE))",
          "shannon(log_base = 2)"
        ),
        version = c("1.0.0.9000", "1.0.0.9000", "1.0.0.9000")
      )
    )
  })
})

# A reminder at each major release: if this fails, add the new major to
# provenance_readers, with a new reader only if the provenance layout changed
# (see AGENTS.md).
test_that("the running major version has a provenance reader", {
  expect_true(
    as.character(micropraxis_major_version()) %in% names(provenance_readers)
  )
})

# A reminder at each major release: if this fails, run
# `just generate_provenance_fixture` and add a test above that reads the new
# fixture.
test_that("the running major version has a saved fixture", {
  path <- test_path(
    "fixtures",
    "provenance",
    sprintf("major_%d.rds", micropraxis_major_version())
  )

  expect_true(file.exists(path))
})
