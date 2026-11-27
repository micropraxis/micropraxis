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
