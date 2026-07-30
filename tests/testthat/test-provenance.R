# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("provenance class hierarchy", {
  it("has the correct s3 class hierarchy", {
    result <- new_provenance()

    expect_s3_class(result, "micropraxis_provenance")
    expect_s3_class(result, "micropraxis")
  })
})

test_that("provenance accumulates", {
  x <- micropraxis(counts = test_counts(), sample_data = test_sample_data())

  x <- replace_zeros_pseudocount(x, value = 0.5)
  expect_length(x$provenance, 2)
  expect_provenance_step(
    x,
    step = "replace_zeros_pseudocount",
    args = list(value = 0.5)
  )

  x <- clr(x, base = 2)
  expect_length(x$provenance, 3)
  expect_provenance_step(x, step = "clr", args = list(base = 2))
})

test_that("add step works", {
  test_that("add_step appends a step record to provenance", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    obj2 <- add_step(obj, step = "my_step", args = list(a = 1), call = NULL)
    expect_length(obj2$provenance, 2L)
    expect_identical(obj2$provenance[[2]]$step, "my_step")
    expect_identical(obj2$provenance[[2]]$args, list(a = 1))
  })

  test_that("add_step with no args defaults to an empty list", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    obj2 <- add_step(obj, step = "my_step", args = list(), call = NULL)
    expect_identical(obj2$provenance[[2]]$args, list())
  })

  test_that("add_step does not mutate the original object", {
    obj <- micropraxis(counts = test_counts(), sample_data = test_sample_data())
    provenance_before <- obj$provenance
    add_step(obj, step = "my_step", args = list(), call = NULL)

    expect_length(obj$provenance, 1L)
    expect_identical(obj$provenance, provenance_before)
  })
})

describe("print.micropraxis_provenance", {
  provenance_chain <- function() {
    micropraxis(counts = test_counts()) |>
      replace_zeros_pseudocount(value = 0.5) |>
      clr(base = 2)
  }

  it("defaults to a pipeline of the original calls", {
    x <- provenance_chain()

    output <- capture.output(print(provenance(x)))

    expect_identical(
      object = output,
      expected = c(
        "micropraxis(counts = test_counts()) |>",
        "  replace_zeros_pseudocount(value = 0.5) |>",
        "  clr(base = 2) "
      )
    )
  })

  it("returns the provenance object invisibly", {
    x <- provenance_chain()

    capture.output(expect_invisible(print(provenance(x))))
  })

  it("errors on an unrecognized method", {
    x <- provenance_chain()

    # TODO: microproxis error
    expect_error(print(provenance(x), method = "bogus"))
  })

  it("errors on an unrecognized argument_style", {
    x <- provenance_chain()

    # TODO: microproxis error
    expect_error(print(provenance(x), argument_style = "bogus"))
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
      expect_match(object = text, regexp = "value = 0.5", fixed = TRUE)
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

  describe("method = 'steps'", {
    it("renders a numbered list, one step per line", {
      x <- provenance_chain()

      output <- capture.output(print(provenance(x), method = "steps"))

      expect_identical(
        object = output,
        expected = c(
          "1. micropraxis(counts = test_counts())",
          "2. replace_zeros_pseudocount(value = 0.5)",
          "3. clr(base = 2)",
          paste0(
            "   ",
            'Aitchison J (1982). "The statistical analysis of compositional ',
            'data." _J. R. Stat. Soc. Series B Stat. Methodol._, *44*(2), ',
            "139-160. ISSN 1369-7412,1467-9868. ",
            "doi:10.1111/j.2517-6161.1982.tb01195.x ",
            "<https://doi.org/10.1111/j.2517-6161.1982.tb01195.x>. "
          )
        )
      )
    })

    it("combines with argument_style = 'compact'", {
      x <- provenance_chain()

      output <- capture.output(
        print(provenance(x), method = "steps", argument_style = "compact")
      )
      text <- paste(output, collapse = "\n")

      expect_match(object = text, regexp = "^1\\. micropraxis")
      expect_match(object = text, regexp = "2 . 3 matrix")
    })

    describe("citations", {
      it("annotates steps that have known citations", {
        x <- provenance_chain()

        output <- capture.output(print(provenance(x), method = "steps"))
        text <- paste(output, collapse = "\n")

        # "clr" (step 3) has a citations/clr.bib entry.
        expect_match(object = text, regexp = "Aitchison")
      })

      it("leaves steps without known citations unannotated", {
        x <- provenance_chain()

        output <- capture.output(print(provenance(x), method = "steps"))

        # "replace_zeros_pseudocount" (step 2) has no citations/*.bib file.
        expect_identical(
          object = output[2],
          expected = "2. replace_zeros_pseudocount(value = 0.5)"
        )
      })

      it("is not shown when method = 'pipeline'", {
        x <- provenance_chain()

        output <- capture.output(print(provenance(x), method = "pipeline"))
        text <- paste(output, collapse = "\n")

        expect_no_match(object = text, regexp = "Aitchison")
      })
    })
  })
})

describe("append_step", {
  it("appends a list containing the step and args", {
    result <- append_step(
      new_provenance(),
      step = "my_step",
      args = list(a = 1),
      call = NULL
    )

    expect_length(object = result, n = 1L)
    expect_identical(object = result[[1]]$step, expected = "my_step")
    expect_identical(object = result[[1]]$args, expected = list(a = 1))
  })

  it("preserves the micropraxis_provenance class", {
    result <- append_step(
      new_provenance(),
      step = "my_step",
      args = list(),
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
      args = list(),
      call = NULL
    )

    expect_s3_class(object = result, class = "micropraxis")
  })

  it("accumulates steps in call order", {
    result <- new_provenance() |>
      append_step(step = "first_step", args = list(), call = NULL) |>
      append_step(step = "second_step", args = list(), call = NULL)

    expect_length(object = result, n = 2L)
    expect_identical(object = result[[1]]$step, expected = "first_step")
    expect_identical(object = result[[2]]$step, expected = "second_step")
  })

  it("does not mutate the original provenance object", {
    original <- new_provenance()
    append_step(original, step = "my_step", args = list(), call = NULL)

    expect_length(object = original, n = 0L)
  })

  describe("when called on a non-provenance object", {
    it("errors via stop_dispatch", {
      expect_error(
        object = append_step(list(), step = "my_step", args = list())
      )
    })
  })
})
