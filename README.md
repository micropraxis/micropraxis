# micropraxis

  <!-- badges: start -->

[![R-CMD-check](https://github.com/micropraxis/micropraxis/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/micropraxis/micropraxis/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/micropraxis/micropraxis/graph/badge.svg)](https://app.codecov.io/gh/micropraxis/micropraxis)

  <!-- badges: end -->

## Minimum R Version

Requires R >= 4.1 (released May 2021). This is for the pipe (`|>`) operator, and many common packages target this as well:

- ggplot2
- vegan

## Hacking

### S3 Classes

All package classes are prefixed with `micropraxis_` and all package classes have `micropraxis` as their most granular class label. This gives:

- `inherits(x, "micropraxis")`: broad package guard
- `inherits(x, "micropraxis_whatever")`: specific type check
- No collision risk on any of our class names
- Dispatch works as you might expect

### AI Tooling

Treat AI-generated output the way you would treat a patch from an unfamiliar contributor: read it, understand it, and own it before committing. See [AGENTS.md](./AGENTS.md) for constraints your tools should respect.
