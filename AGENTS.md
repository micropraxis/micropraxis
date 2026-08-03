# AGENTS.md

Guidelines for AI coding assistants operating on this repository.

## Character Encoding

In source files (R, C++, headers), restrict all code, identifiers, and comments to ASCII. No smart quotes, em-dashes, or non-breaking spaces. Unicode is only permitted in user-facing string literals when explicitly required.

## Code Style

- Base R only. No tidyverse, no rlang, no magrittr. Use the base pipe (`|>`) and base R idioms throughout.
- Mandatory S3 generics. All public accessors and object operations must be S3 generics, even if they currently have only a single default or class method.
- No abbreviations in public-facing names. Functions, S3 generics, methods, and arguments that are exported or otherwise part of the public API must use full words (`sample_count`, not `nsamples`; `feature_count`, not `nfeat`). Abbreviations are acceptable only in test code, local variables, or other code
  that never crosses the package boundary.
- Explicitness over abstraction. Prefer clear, direct code over clever generalization. Use `match.arg()` and `switch()` for dispatch. Always use `drop = FALSE` when subsetting matrices or data frames.
- No unsolicited changes. Do not modify lines or files unrelated to the task. Do not refactor or restyle code that isn't broken.
- Preserve existing comments. Do not remove, rewrite, relocate, or shorten existing comments unless the task explicitly requires updating the documented behaviour or the comment is demonstrably incorrect.
- Inline rationale, don't append it. If you would include "Notes", "Design Decisions", "Caveats", or similar sections in your response, place that content as comments adjacent to the relevant code or tests instead. Comments should explain why something is implemented a particular way, documenting assumptions, invariants, edge cases, and non-obvious testing rationale, not restate what the code already does.
- No placeholders. All generated code must be complete and functional. Do not emit `# TODO: implement` stubs.

## File Organization

- Every generic that expresses an operation shared across two or more classes (accessors like `feature_count()`, algorithms like `shannon()`) is co-located in a single file named after the generic: the generic definition, `.default`, and all class methods live together (e.g. `R/feature_count.R` contains `feature_count`, `feature_count.default`, `feature_count.wibble`, `feature_count.wobble`). This applies from the first implementation, even before a second class method exists, so file placement never depends on a judgment call.
- Generics that describe a single class's own representation or validity (`print.*`, `format.*`, `summary.*`, `is.*`, constructors, validators) stay in that class's file, since there is nothing cross-class to keep consistent.
- Rule of thumb: if understanding one method requires reading the others to keep behaviour consistent, they belong in one file. If a method only describes its own class, it belongs with the class.

## Dependencies

Do not introduce new R package or C++ dependencies without explicit approval. Minimal-dependency policy is a core design principle.

## Testing

Write BDD-style tests using `describe()` and `it()`. Use `describe()` to group by capability or behaviour; use `it()` for individual specifications. Reserve `test_that()` for simple isolated assertions that don't benefit from grouping. Nesting `describe()`/`it()` blocks arbitrarily is fine and encouraged.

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

- Tests cover behaviour and business rules, not implementation details.
- All public API functions must be tested.
- Tests for `R/{name}.R` go in `tests/testthat/test-{name}.R`.
- Use helpers and fixtures from `tests/testthat/helper-*.R` where appropriate.
- Use named arguments in expectations: `expect_equal(object = ..., expected = ...)`.

## Documentation

- Every exported function must have roxygen2 documentation.
- Internal functions do not need roxygen2 documentation. A plain comment above the function is sufficient if the purpose isn't obvious from the name and signature.
- Wrap roxygen2 comments at 80 characters.
- Use sentence case for headings and US English spelling.

## Workflow Instructions

- If file editing tools are disabled or unavailable, provide the full code or documentation snippet(s) directly in the chat along with clear instructions on where to insert them.
- Always check the `justfile` first before running commands. Only use ad-hoc `Rscript --vanilla -e` if no `just` recipe fits. Do not create temporary `.R` files.

### Preferred Commands

- Test R: `just test_O2_debug_native` (_Avoid_ `just test`—lacks C++ optimizations)
- Test single R file: `just test_file <id>` (e.g., `just test_file transform`)
- Test C++: `just test_cpp`
- Document: `just document`
- Lint: `just lint` or `just lint_file <file>`
- Package check: `just check`
