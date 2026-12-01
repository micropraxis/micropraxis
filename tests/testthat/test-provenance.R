# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("provenance class hierarchy", {
  it("has the correct s3 class hierarchy", {
    result <- new_provenance()

    expect_s3_class(result, "micropraxis_provenance")
    expect_s3_class(result, "micropraxis")
  })
})

# The step layout is public, so changing these names is a versioned change and
# must be deliberate. read_provenance() also depends on them.
describe("provenance step fields", {
  it("are exactly step, arguments, call, and version", {
    x <- micropraxis(counts = test_counts())

    expect_named(
      object = provenance(x)[[1]],
      expected = c("step", "arguments", "call", "version")
    )
  })
})

test_that("provenance accumulates", {
  x <- micropraxis(counts = test_counts(), sample_data = test_sample_data())

  x <- replace_zeros_constant(x, zero_replacement_value = 0.5)
  expect_length(provenance(x), 2)
  expect_provenance_step(
    x,
    step = "replace_zeros_constant",
    arguments = list(zero_replacement_value = 0.5)
  )

  x <- clr(x, log_base = 2)
  expect_length(provenance(x), 3)
  expect_provenance_step(x, step = "clr", arguments = list(log_base = 2))
})

test_that("add step works", {
  test_that("add_step appends a step record to provenance", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    obj2 <- add_step(
      obj,
      step = "my_step",
      arguments = list(a = 1),
      call = NULL
    )
    expect_length(provenance(obj2), 2L)
    expect_identical(provenance(obj2)[[2]]$step, "my_step")
    expect_identical(provenance(obj2)[[2]]$arguments, list(a = 1))
  })

  test_that("add_step with no arguments defaults to an empty list", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    obj2 <- add_step(obj, step = "my_step", arguments = list(), call = NULL)
    expect_identical(provenance(obj2)[[2]]$arguments, list())
  })

  test_that("add_step does not mutate the original object", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    provenance_before <- provenance(obj)
    add_step(obj, step = "my_step", arguments = list(), call = NULL)

    expect_length(provenance(obj), 1L)
    expect_identical(provenance(obj), provenance_before)
  })
})

describe("print.micropraxis_provenance", {
  provenance_chain <- function() {
    micropraxis(counts = test_counts()) |>
      replace_zeros_constant(zero_replacement_value = 0.5) |>
      clr(log_base = 2)
  }

  it("defaults to a pipeline of the original calls", {
    x <- provenance_chain()

    output <- capture.output(print(provenance(x)))

    expect_identical(
      object = output,
      expected = c(
        "micropraxis(counts = test_counts()) |>",
        "  replace_zeros_constant(zero_replacement_value = 0.5) |>",
        "  clr(log_base = 2) "
      )
    )
  })

  it("returns the provenance object invisibly", {
    x <- provenance_chain()

    capture.output(expect_invisible(print(provenance(x))))
  })

  it("errors on an unrecognized layout", {
    x <- provenance_chain()

    expect_error(
      print(provenance(x), layout = "bogus"),
      class = "micropraxis_argument_error"
    )
  })

  it("errors on an abbreviated layout instead of matching the prefix", {
    x <- provenance_chain()

    expect_error(
      print(provenance(x), layout = "step"),
      class = "micropraxis_argument_error"
    )
  })

  it("errors on an abbreviated argument name instead of matching the prefix", {
    x <- provenance_chain()

    expect_error(
      print(provenance(x), arg = "full"),
      class = "micropraxis_argument_error"
    )
  })

  it("errors on a positional layout instead of ignoring it", {
    x <- provenance_chain()

    expect_error(
      print(provenance(x), "steps"),
      class = "micropraxis_argument_error"
    )
  })

  it("errors on an unrecognized argument_style", {
    x <- provenance_chain()

    expect_error(
      print(provenance(x), argument_style = "bogus"),
      class = "micropraxis_argument_error"
    )
  })

  it("errors on an abbreviated argument_style instead of matching the prefix", {
    x <- provenance_chain()

    expect_error(
      print(provenance(x), argument_style = "comp"),
      class = "micropraxis_argument_error"
    )
  })

  describe("argument_style", {
    it("'call' shows the arguments as they were written by the caller", {
      x <- provenance_chain()

      output <- capture.output(
        print(provenance(x), argument_style = "call")
      )

      expect_match(
        object = paste(output, collapse = "\n"),
        regexp = "micropraxis(counts = test_counts())",
        fixed = TRUE
      )
    })

    it("'compact' summarizes evaluated argument values", {
      x <- provenance_chain()

      output <- capture.output(
        print(provenance(x), argument_style = "compact")
      )
      text <- paste(output, collapse = "\n")

      # The counts matrix should be summarized rather than shown by name or
      # dumped in full.
      expect_match(object = text, regexp = "2 . 3 matrix")
      expect_no_match(object = text, regexp = "test_counts")
      expect_match(
        object = text,
        regexp = "zero_replacement_value = 0.5",
        fixed = TRUE
      )
    })

    it("'full' deparses the full evaluated argument values", {
      x <- provenance_chain()

      output <- capture.output(
        print(provenance(x), argument_style = "full")
      )
      text <- paste(output, collapse = "\n")

      # The actual matrix contents should show up, not just a summary or the
      # variable name used to construct it.
      expect_match(object = text, regexp = "sample_1", fixed = TRUE)
      expect_no_match(object = text, regexp = "test_counts")
    })
  })

  # Tests that compare whole lines mock the version, since each step shows it.
  describe("layout = 'steps'", {
    it("renders a numbered list, one step per line", {
      local_mocked_bindings(micropraxis_version = function() "1.2.0")
      x <- provenance_chain()

      output <- capture.output(print(provenance(x), layout = "steps"))

      # the first two steps don't have citations
      expect_identical(
        object = output[1:3],
        expected = c(
          "1. micropraxis(counts = test_counts()) [micropraxis 1.2.0]",
          "2. replace_zeros_constant(zero_replacement_value = 0.5) [micropraxis 1.2.0]",
          "3. clr(log_base = 2) [micropraxis 1.2.0]"
        )
      )

      # but the third step does
      expect_match(output[4], "^ +Aitchison J \\(1982\\)\\.")
    })

    it("shows the version that ran each step", {
      x <- with_mocked_bindings(
        micropraxis(counts = test_counts()),
        micropraxis_version = function() "1.2.0"
      )
      x <- with_mocked_bindings(
        replace_zeros_constant(x, zero_replacement_value = 0.5),
        micropraxis_version = function() "1.3.1"
      )

      output <- capture.output(print(provenance(x), layout = "steps"))

      # print() ends the last line with a space, from cat(text, "\n").
      expect_identical(
        object = output,
        expected = c(
          "1. micropraxis(counts = test_counts()) [micropraxis 1.2.0]",
          "2. replace_zeros_constant(zero_replacement_value = 0.5) [micropraxis 1.3.1] "
        )
      )
    })

    it("combines with argument_style = 'compact'", {
      x <- provenance_chain()

      output <- capture.output(
        print(provenance(x), layout = "steps", argument_style = "compact")
      )
      text <- paste(output, collapse = "\n")

      expect_match(object = text, regexp = "^1\\. micropraxis")
      expect_match(object = text, regexp = "2 . 3 matrix")
    })

    describe("citations", {
      it("annotates steps that have known citations", {
        x <- provenance_chain()

        output <- capture.output(print(provenance(x), layout = "steps"))
        text <- paste(output, collapse = "\n")

        # "clr" (step 3) has a citations/clr.bib entry.
        expect_match(object = text, regexp = "Aitchison")
      })

      it("leaves steps without known citations unannotated", {
        local_mocked_bindings(micropraxis_version = function() "1.2.0")
        x <- provenance_chain()

        output <- capture.output(print(provenance(x), layout = "steps"))

        # "replace_zeros_constant" (step 2) has no citations/*.bib file.
        expect_identical(
          object = output[2],
          expected = "2. replace_zeros_constant(zero_replacement_value = 0.5) [micropraxis 1.2.0]"
        )
      })

      it("is not shown when layout = 'pipeline'", {
        x <- provenance_chain()

        output <- capture.output(print(provenance(x), layout = "pipeline"))
        text <- paste(output, collapse = "\n")

        expect_no_match(object = text, regexp = "Aitchison")
      })
    })
  })
})

describe("append_step", {
  it("appends a list containing the step and arguments", {
    result <- append_step(
      new_provenance(),
      step = "my_step",
      arguments = list(a = 1),
      call = NULL
    )

    expect_length(object = result, n = 1L)
    expect_identical(object = result[[1]]$step, expected = "my_step")
    expect_identical(object = result[[1]]$arguments, expected = list(a = 1))
  })

  it("preserves the micropraxis_provenance class", {
    result <- append_step(
      new_provenance(),
      step = "my_step",
      arguments = list(),
      call = NULL
    )

    # regression test: append() strips class attributes because it calls c()
    # under the hood, silently downgrading the result to a bare list
    expect_s3_class(object = result, class = "micropraxis_provenance")
  })

  it("preserves the micropraxis class", {
    result <- append_step(
      new_provenance(),
      step = "my_step",
      arguments = list(),
      call = NULL
    )

    expect_s3_class(object = result, class = "micropraxis")
  })

  it("records the running version on the step as a string", {
    local_mocked_bindings(micropraxis_version = function() "1.3.1")

    result <- append_step(
      new_provenance(),
      step = "my_step",
      arguments = list(),
      call = NULL
    )

    expect_identical(object = result[[1]]$version, expected = "1.3.1")
  })

  # regression test: rebuilding the object with structure(..., class = ...)
  # kept the class but dropped every other attribute, including the stamp
  it("preserves the provenance object's version stamp", {
    original <- new_provenance()

    result <- append_step(
      original,
      step = "my_step",
      arguments = list(),
      call = NULL
    )

    expect_identical(
      object = attr(result, "micropraxis_major_version"),
      expected = attr(original, "micropraxis_major_version")
    )
  })

  it("accumulates steps in call order", {
    result <- new_provenance() |>
      append_step(step = "first_step", arguments = list(), call = NULL) |>
      append_step(step = "second_step", arguments = list(), call = NULL)

    expect_length(object = result, n = 2L)
    expect_identical(object = result[[1]]$step, expected = "first_step")
    expect_identical(object = result[[2]]$step, expected = "second_step")
  })

  it("does not mutate the original provenance object", {
    original <- new_provenance()
    append_step(original, step = "my_step", arguments = list(), call = NULL)

    expect_length(object = original, n = 0L)
  })

  describe("when called on a non-provenance object", {
    it("errors via stop_dispatch", {
      expect_error(
        object = append_step(list(), step = "my_step", arguments = list())
      )
    })
  })
})

describe("provenance", {
  clr_dataset <- micropraxis(
    counts = moving_pictures$counts[, 1:10],
    sample_data = moving_pictures$sample_data
  ) |>
    replace_zeros_constant(0.5) |>
    clr(log_base = exp(1))

  it("returns the provenance chain of a shannon result", {
    result <- micropraxis(counts = test_counts()) |>
      shannon(log_base = 2)

    expect_identical(
      object = vapply(provenance(result), `[[`, character(1), "step"),
      expected = c("micropraxis", "shannon")
    )
  })

  # Quantified alpha results inherit from micropraxis_alpha, so they get the
  # same method.
  it("returns the provenance chain of a quantified shannon result", {
    result <- micropraxis(
      counts = test_counts(),
      sample_data = test_sample_data()
    ) |>
      test_divnet_community_estimates(~group) |>
      shannon(log_base = 2)

    expect_identical(
      object = provenance(result)[[length(provenance(result))]]$step,
      expected = "shannon"
    )
  })

  it("returns the provenance chain of a pca result", {
    result <- pca(clr_dataset)

    expect_identical(
      object = provenance(result)[[length(provenance(clr_dataset)) + 1]]$step,
      expected = "pca"
    )
  })

  it("returns the provenance chain of a permanova result", {
    result <- permanova(
      clr_dataset,
      grouping_variable = "body_site",
      permutation_count = 3
    )

    expect_identical(
      object = provenance(result)[[length(provenance(clr_dataset)) + 1]]$step,
      expected = "permanova"
    )
  })

  it("returns the provenance chain of a permdisp result", {
    result <- permdisp(
      clr_dataset,
      grouping_variable = "body_site",
      permutation_count = 3,
      ordination_maximum_dimensions = 2
    )

    expect_identical(
      object = provenance(result)[[length(provenance(clr_dataset)) + 1]]$step,
      expected = "permdisp"
    )
  })

  it("refuses an object from another major version", {
    x <- micropraxis(counts = test_counts())
    attr(x, "micropraxis_major_version") <- micropraxis_major_version() + 1L

    expect_error(provenance(x), class = "micropraxis_version_error")
  })

  it("returns the provenance chain of a symmetric_phi result", {
    result <- symmetric_phi(
      clr_dataset,
      cutoffs = seq(from = 0.1, to = 1, by = 0.1),
      permutation_count = 3,
      target_false_discovery_rate = 0.1
    )

    expect_identical(
      object = provenance(result)[[length(provenance(clr_dataset)) + 1]]$step,
      expected = "symmetric_phi"
    )
  })
})
