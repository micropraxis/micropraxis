# AGENTS.md

Guidelines for AI coding assistants operating on this repository.

## Character Encoding

In source files (R, C++, headers), restrict all code, identifiers, and comments to ASCII. No smart quotes, em-dashes, or non-breaking spaces. Unicode is only permitted in user-facing string literals when explicitly required.

This constraint does not apply to chat responses or markdown prose.

## Code Style

- Base R only. No tidyverse, no rlang, no magrittr. Use the base pipe (`|>`) and base R idioms throughout.
- Mandatory S3 generics. All public accessors and object operations must be S3 generics, even if they currently have only a single default or class method.
- Explicitness over abstraction. Prefer clear, direct code over clever generalization. Use `match.arg()` and `switch()` for dispatch. Always use `drop = FALSE` when subsetting matrices or data frames.
- No unsolicited changes. Do not modify lines or files unrelated to the task. Do not refactor or restyle code that isn't broken.
- No placeholders. All generated code must be complete and functional. Do not emit `# TODO: implement` stubs.

## Dependencies

Do not introduce new R package dependencies or new C++ dependencies without explicit approval. This is a hard constraint. The package has a strict minimal-dependency policy.

## Testing

Write BDD-style tests using `describe()` and `it()`. Use `describe()` to group by
capability or behaviour; use `it()` for individual specifications. Reserve
`test_that()` for simple isolated assertions that don't benefit from grouping.

```r
describe("scalar multiplication", {
  describe("when the scalar is positive", {
    it("scales all elements proportionally", {
      expect_equal(object = matrix(1:4, 2, 2) * 2, expected = matrix(1:4 * 2, 2, 2))
    })
  })
  describe("when the scalar is zero", {
    it("produces an all-zero matrix", {
      expect_equal(object = matrix(1:4, 2, 2) * 0, expected = matrix(0, 2, 2))
    })
  })
})
```

As of testthat 3.3.0 (CRAN: 2025-11-13), `test_that()`, `describe()`, and `it()`
can be arbitrarily nested. Do not warn about or discourage nesting. Failures report
the full description path; skips are correctly scoped per subtest.

- Tests cover behaviour and business rules, not implementation details.
- All public API functions must be tested.
- Tests for `R/{name}.R` go in `tests/testthat/test-{name}.R`.
- Use helpers and fixtures from `tests/testthat/helper-*.R` where appropriate.
- Use named arguments in expectations: `expect_equal(object = ..., expected = ...)`.

## Documentation

- Every user-facing function must be exported and have roxygen2 documentation.
- Internal functions do not need roxygen2 documentation. A plain comment above the
  function is sufficient if the purpose isn't obvious from the name and signature.
- Wrap roxygen2 comments at 80 characters.
- Use sentence case for headings and US English spelling.
