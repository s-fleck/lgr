---
name: r-package-development
description: R package development with devtools, testthat, and roxygen2. Use when the user is working on an R package, running tests, writing documentation, or building package infrastructure.
metadata:
  author: "Simon P. Couch (@simonpcouch), Stefan Fleck"
  version: "2.0.0"
---

# R Package Development

## Commands

| Task                                     | Command                                                                  |
| ---------------------------------------- | ------------------------------------------------------------------------ |
| Load package and run code                | `Rscript -e "devtools::load_all(); <code>"`                              |
| Run all tests                            | `Rscript -e "devtools::test()"`                                          |
| Run tests for files matching `<name>`    | `Rscript -e "devtools::test(filter = '^<name>')"`                        |
| Run tests for `R/<name>.R`               | `Rscript -e "devtools::test_active_file('R/<name>.R')"`                  |
| Run single test `<desc>` in `R/<name>.R` | `Rscript -e "devtools::test_active_file('R/<name>.R', desc = '<desc>')"` |
| Regenerate documentation                 | `Rscript -e "devtools::document()"`                                      |
| Check pkgdown site                       | `Rscript -e "pkgdown::check_pkgdown()"`                                  |
| Run R CMD check                          | `Rscript -e "devtools::check()"`                                         |
| Format code                              | `air format .`                                                           |
| Check formatting                         | `air format . --check`                                                   |

## Coding

- Run `air format .` after generating any code. If the project has a clean `air format . --check` baseline (Air 0.12.0, typically pinned in CI), formatting whole files is safe; otherwise format only the files you touched.
- Use the base pipe `|>`, not the magrittr pipe `%>%`.
- Anonymous functions: use `\() ...` for single-line; use `function() { ... }` otherwise.

## Testing

- Tests for `R/<name>.R` go in `tests/testthat/test-<name>.R`.
- Write a test for every new code change.
- Place new tests next to similar existing tests.
- Keep tests minimal with few comments.
- Prefer specific expectations over `expect_true()` / `expect_false()` for better failure messages.
- For errors and warnings, use `expect_error()` and `expect_warning()` with `class =` or `regexp =`. Use `expect_snapshot(error = TRUE)` when the full wording or layout of the message matters.

## Documentation

- Export every user-facing function and add roxygen2 documentation.
- Wrap roxygen comments at 80 characters.
- Do not add roxygen documentation to internal functions.
- Run `devtools::document()` after every roxygen2 change.

## pkgdown documentation

- if `_pkgdown.yml` exists:
  - When adding a new public documentation topic, also add it to `_pkgdown.yml`
  - Run `pkgdown::check_pkgdown()` to verify all topics appear in the reference index
- otherwise ignore all instructions related to `pkgdown`

## NEWS.md

- Add a bullet for every user-facing change. Skip bullets for minor doc changes or internal refactors.
- Each bullet: one or more sentences, no line wraps, mentions the related issue in parentheses.
- Start bullets that relate to a specific function with the function name.
- Order bullets alphabetically by function name; unrelated bullets go first.

## Imports & NAMESPACE

- Reference non-base-package functions with `::`, unless already imported via `@import` or `@importFrom`.
- Do **not** add or remove `@import` / `@importFrom` directives — leave that to the user.
- Never edit `NAMESPACE` directly. You may freely delete and regenerate with `devtools::document()` any time you see fit.

## Dependencies

- Avoid adding new dependencies. If a new package could help, suggest it to the user instead of using it automatically.
- Run `usethis::use_tidy_description()` after modifying `DESCRIPTION`.
