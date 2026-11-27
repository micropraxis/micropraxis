describe("new_micropraxis_object()", {
  it("appends the root class and stamps the running major version", {
    x <- new_micropraxis_object(list(a = 1), class = "micropraxis_thing")

    expect_identical(
      object = class(x),
      expected = c("micropraxis_thing", "micropraxis")
    )
    expect_identical(
      object = attr(x, "micropraxis_major_version", exact = TRUE),
      expected = micropraxis_major_version()
    )
  })

  describe("with internal attributes", {
    it("sets them as attributes, not list elements", {
      x <- new_micropraxis_object(
        list(a = 1),
        class = "micropraxis_thing",
        attributes = list(micropraxis_secret = "hidden")
      )

      expect_named(object = unclass(x), expected = "a")
      expect_identical(
        object = attr(x, "micropraxis_secret", exact = TRUE),
        expected = "hidden"
      )
    })

    it("rejects a name without the micropraxis_ prefix", {
      expect_error(
        new_micropraxis_object(
          list(a = 1),
          class = "micropraxis_thing",
          attributes = list(secret = "hidden")
        ),
        class = "micropraxis_internal_error"
      )
    })

    it("rejects unnamed attributes", {
      expect_error(
        new_micropraxis_object(
          list(a = 1),
          class = "micropraxis_thing",
          attributes = list("hidden")
        ),
        class = "micropraxis_internal_error"
      )
    })

    it("rejects duplicated names", {
      expect_error(
        new_micropraxis_object(
          list(a = 1),
          class = "micropraxis_thing",
          attributes = list(micropraxis_secret = 1, micropraxis_secret = 2)
        ),
        class = "micropraxis_internal_error"
      )
    })

    # The stamp is owned by new_micropraxis_object(); letting a constructor
    # pass it would allow an object to claim a major version it wasn't
    # built by.
    it("rejects overriding the version stamp", {
      expect_error(
        new_micropraxis_object(
          list(a = 1),
          class = "micropraxis_thing",
          attributes = list(micropraxis_major_version = 99L)
        ),
        class = "micropraxis_internal_error"
      )
    })
  })
})

# The fallback is exercised through a class that no package method overrides,
# so these tests keep holding as real classes gain print methods of their own.
describe("print.micropraxis()", {
  it("lists each public field with a short summary", {
    x <- new_micropraxis_object(
      list(
        values = matrix(0, nrow = 30, ncol = 5),
        sample_data = data.frame(group = c("a", "b", "c")),
        method = "aitchison",
        p_value = 0.0123456,
        null_distribution = rep(1, 999),
        groups = factor(c("a", "b", "b")),
        output = list(a = 1, b = 2),
        taxonomy = NULL,
        provenance = new_micropraxis_object(
          list(),
          class = "micropraxis_provenance"
        )
      ),
      class = "micropraxis_thing"
    )

    expect_snapshot(print(x))
  })

  it("does not show internal attributes", {
    x <- new_micropraxis_object(
      list(a = 1),
      class = "micropraxis_thing",
      attributes = list(micropraxis_secret = "hidden")
    )

    output <- paste(capture.output(print(x)), collapse = "\n")

    expect_no_match(object = output, regexp = "micropraxis_secret|hidden")
    expect_no_match(object = output, regexp = "micropraxis_major_version")
  })

  it("says so when the object has no fields", {
    x <- new_micropraxis_object(list(), class = "micropraxis_thing")

    expect_output(
      object = print(x),
      regexp = "A micropraxis_thing object with no fields."
    )
  })

  it("returns the object invisibly", {
    x <- new_micropraxis_object(list(a = 1), class = "micropraxis_thing")

    capture.output(result <- expect_invisible(print(x)))
    expect_identical(object = result, expected = x)
  })

  it("is refused for an object from another major version", {
    x <- new_micropraxis_object(list(a = 1), class = "micropraxis_thing")
    attr(x, "micropraxis_major_version") <- micropraxis_major_version() + 1L

    expect_error(print(x), class = "micropraxis_version_error")
  })
})
