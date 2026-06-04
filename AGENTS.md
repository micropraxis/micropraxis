# AGENTS.md

Guidelines for AI coding assistants operating on this repository.

## Character Encoding

In source files (R, C++, headers), restrict all code, identifiers, and comments to ASCII. No smart quotes, em-dashes, or non-breaking spaces. Unicode is only permitted in user-facing string literals when explicitly required.

This constraint does not apply to chat responses or markdown prose.

## Code Style

- Base R only. No tidyverse, no rlang, no magrittr. Use the base pipe (`|>`) and base R idioms throughout.
- Explicitness over abstraction. Prefer clear, direct code over clever generalization. Use `match.arg()` and `switch()` for dispatch. Always use `drop = FALSE` when subsetting matrices or data frames.
- No unsolicited changes. Do not modify lines or files unrelated to the task. Do not refactor or restyle code that isn't broken.
- No placeholders. All generated code must be complete and functional. Do not emit `# TODO: implement` stubs.

## Dependencies

Do not introduce new R package dependencies or new C++ dependencies without explicit approval. This is a hard constraint. The package has a strict minimal-dependency policy.
