# SPDX-License-Identifier: GPL-3.0
# SPDX-FileCopyrightText: 2026 micropraxis authors

describe("citation_keys_for_step", {
  it("returns the bibtex keys for a step with a citations/*.bib file", {
    expect_identical(
      object = citation_keys_for_step("clr"),
      expected = "Aitchison1982-xi"
    )
  })

  it("returns multiple keys in file order for a step with several citations", {
    expect_identical(
      object = citation_keys_for_step("symmetric_phi"),
      expected = c("Lovell2015-iy", "Quinn2017-vk")
    )
  })

  it("returns character(0) for a step with no citations/*.bib file", {
    expect_identical(
      object = citation_keys_for_step("not_a_real_step"),
      expected = character(0)
    )
  })
})

describe("step_citation_keys", {
  it("only has steps named after exported functions", {
    # Provenance steps are named after the exported function that records
    # them, so a citations/*.bib file left behind by a function rename, or
    # a misspelled one, shows up here as a step that is not exported.
    expect_in(
      object = names(step_citation_keys),
      expected = getNamespaceExports("micropraxis")
    )
  })
})

describe("citation_entries_for_keys", {
  it("returns a bibentry for each requested key, in the requested order", {
    result <- citation_entries_for_keys(c("Quinn2017-vk", "Lovell2015-iy"))

    expect_s3_class(object = result, class = "bibentry")
    expect_length(object = result, n = 2L)
    expect_identical(object = result[[1]]$key, expected = "Quinn2017-vk")
    expect_identical(object = result[[2]]$key, expected = "Lovell2015-iy")
  })

  it("returns a length-0 bibentry for an empty key vector", {
    result <- citation_entries_for_keys(character(0))

    expect_length(object = result, n = 0L)
  })

  it("errors if a key has no matching citation entry", {
    # TODO: test specific error
    expect_error(citation_entries_for_keys("no-such-key"))
  })

  describe("when the same key is shared across multiple steps", {
    it("resolves to the same single entry", {
      # Zhou2022-oz appears verbatim in both linda.bib and
      # replace_zeros_linda.bib; both steps should resolve to the same
      # underlying entry.
      from_linda <- citation_entries_for_keys(citation_keys_for_step("linda"))
      from_replace_zeros_linda <- citation_entries_for_keys(
        citation_keys_for_step("replace_zeros_linda")
      )

      expect_identical(object = from_linda, expected = from_replace_zeros_linda)
    })
  })
})

describe("step_citation_text", {
  it("renders formatted citation text for a step with citations", {
    result <- step_citation_text("clr")

    expect_length(object = result, n = 1L)
    expect_match(object = result, regexp = "Aitchison")
    expect_match(object = result, regexp = "compositional data")
  })

  it("renders one string per citation for a step with several citations", {
    result <- step_citation_text("symmetric_phi")

    expect_length(object = result, n = 2L)
  })

  it("returns character(0) for a step with no citations", {
    expect_identical(
      object = step_citation_text("not_a_real_step"),
      expected = character(0)
    )
  })

  it("collapses each citation to a single line with no embedded newlines", {
    result <- step_citation_text("clr")

    expect_false(any(grepl("\n", result, fixed = TRUE)))
  })
})
