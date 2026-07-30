# micropraxis

<!-- badges: start -->

[![R-CMD-check](https://github.com/micropraxis/micropraxis/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/micropraxis/micropraxis/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/micropraxis/micropraxis/graph/badge.svg)](https://app.codecov.io/gh/micropraxis/micropraxis)

<!-- badges: end -->

## Releases

Development happens on `main`, which is usually working but occasionally in flux. Tagged releases are the recommended versions for regular use and reproducible work.

## Minimum R Version

Requires R >= 4.1 (released May 2021). This is for the pipe (`|>`) operator, and many common packages target this as well:

- ggplot2
- vegan

## Hacking

### Citations

If you update the citations bibtex files, be sure to re-run the `just generate_citations_data` recipe.

### S3 Classes

All package classes are prefixed with `micropraxis_` and all package classes have `micropraxis` as their most granular class label. This gives:

- `inherits(x, "micropraxis")`: broad package guard
- `inherits(x, "micropraxis_whatever")`: specific type check
- No collision risk on any of our class names
- Dispatch works as you might expect

### Git Hygiene

- Keep commits small and purposeful. Ideally, each one should represent a single logical change and leave the codebase in a working state. Write subject lines as imperative verb phrases ("Add", "Fix", "Remove") and use the body to explain why when it isn't obvious from the diff.
- Before opening a PR or pushing to `main`, do a quick rebase pass: squash fixups, drop noise, reorder where it helps. The goal is a history that reads like a series of decisions rather than a work diary. If the subject line describes multiple logical units, that's often a sign to split the commit.
- Commit only project files; handle editor artifacts and local config in your global gitignore.
- The commits in this repo are (mostly) a reasonable style reference.

### AI Tooling

Treat AI-generated output the way you would treat a patch from an unfamiliar contributor: read it, understand it, and own it before committing. See [AGENTS.md](./AGENTS.md) for constraints your tools should respect.
