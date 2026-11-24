# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("micropraxis_major_version()", {
  it("returns the major of a development version as an integer", {
    local_mocked_bindings(micropraxis_version = function() "2.3.0.9000")

    expect_identical(object = micropraxis_major_version(), expected = 2L)
  })
})

# The installed version is mocked so these tests, and the snapshots, don't
# change with each release.
describe("check_object_version()", {
  it("returns the object invisibly when its major matches the running one", {
    local_mocked_bindings(micropraxis_version = function() "2.3.0")
    x <- micropraxis(counts = test_counts())
    attr(x, "micropraxis_major_version") <- 2L

    expect_invisible(check_object_version(x))
    expect_identical(object = check_object_version(x), expected = x)
  })

  describe("when the object is from an older major", {
    it("stops with a version error carrying both major versions", {
      local_mocked_bindings(micropraxis_version = function() "2.3.0")
      x <- micropraxis(counts = test_counts())
      attr(x, "micropraxis_major_version") <- 1L

      error <- expect_error(
        check_object_version(x),
        class = "micropraxis_version_error"
      )

      expect_identical(object = error$object_version, expected = 1L)
      expect_identical(object = error$current_version, expected = 2L)
    })

    it("says to rebuild it or reinstall the older major", {
      local_mocked_bindings(micropraxis_version = function() "2.3.0")
      x <- micropraxis(counts = test_counts())
      attr(x, "micropraxis_major_version") <- 1L

      expect_snapshot(check_object_version(x), error = TRUE)
    })
  })

  describe("when the object is from a newer major", {
    it("stops with a version error carrying both major versions", {
      local_mocked_bindings(micropraxis_version = function() "2.3.0")
      x <- micropraxis(counts = test_counts())
      attr(x, "micropraxis_major_version") <- 3L

      error <- expect_error(
        check_object_version(x),
        class = "micropraxis_version_error"
      )

      expect_identical(object = error$object_version, expected = 3L)
      expect_identical(object = error$current_version, expected = 2L)
    })

    it("says to rebuild it or update micropraxis", {
      local_mocked_bindings(micropraxis_version = function() "2.3.0")
      x <- micropraxis(counts = test_counts())
      attr(x, "micropraxis_major_version") <- 3L

      expect_snapshot(check_object_version(x), error = TRUE)
    })
  })

  # Objects made before stamping existed have no stamp. They count as major 0,
  # so the 1.x series refuses them.
  describe("when the object has no stamp", {
    it("stops with a version error naming major 0", {
      local_mocked_bindings(micropraxis_version = function() "1.0.0")
      x <- micropraxis(counts = test_counts())
      attr(x, "micropraxis_major_version") <- NULL

      error <- expect_error(
        check_object_version(x),
        class = "micropraxis_version_error"
      )

      expect_identical(object = error$object_version, expected = 0L)
      expect_identical(object = error$current_version, expected = 1L)
    })
  })
})
