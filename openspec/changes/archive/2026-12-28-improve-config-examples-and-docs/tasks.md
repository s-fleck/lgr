# Tasks

Implement `fix-config-review-findings` first.

## 1. Example configs

- [x] 1.1 Rewrite `production.yaml` as described in design.md. Verify with tests that it works in an empty directory without environment variables, that errors of listed and unlisted loggers are written with level 200, and that `LOG_LEVEL` and `LOG_FILE` have an effect. Adapt the existing test "production configs work in an empty directory" in `tests/testthat/test_load_config.R`, which expects an `info` event of `mypkg` in the file, to the new example
- [x] 1.2 Remove `recommended.yaml`, `production.json` and `inst/draft_vignettes/lgr-configs.Rmd`, and use a JSON fixture in the test "production configs work in an empty directory", which reads `production.json` as well as `production.yaml`. Verify that no reference to the removed files is left outside `openspec/changes/`, `revdep/` and the entry in `NEWS.md` about the removal, and that the tests pass
- [x] 1.3 Start `minimal.yaml` and `advanced.yaml` with a comment that says what they are for; the one in `advanced.yaml` currently describes a past change. Verify with a test that all examples are valid without warnings
- [x] 1.4 Mention the examples in `?config` and the vignette, with `system.file("configs", package = "lgr")`. Document in `?config` that the path of an `AppenderFile` is used as given for every write, so that a relative path follows the working directory at the time of writing, also after a later `setwd()`, and recommend absolute paths where that matters. Verify that `man/` is regenerated and the vignette builds

## 2. JSON Schema

- [x] 2.1 Accept `$schema` in `validate_config()`, `load_config()` and the JSON Schema. Verify with tests that a JSON config with `$schema` gives the same result as without, that `$schemas` is still rejected, and with a JSON Schema validator that the key is accepted
- [x] 2.2 Copy the schema to `docs/` in `.github/workflows/pkgdown.yaml` before the deploy steps. Verify by running the build and the copy step locally that `docs/lgr-config-schema.json` is identical to the file in `inst/`
- [x] 2.3 Show in `?config_schema_file` and the vignette how to connect the schema in YAML and JSON files, and that the published schema belongs to the newest version. Add `$schema` to the list in "Top-level structure" in `?config` and in "Format reference" in the vignette. Verify that `man/` is regenerated and that the JSON example passes `validate_config()`

## 3. Integration

- [x] 3.1 Extend the existing entries in `NEWS.md` following the `r-news-styleguide` skill, with at most one new entry, which mentions the removal of `recommended.yaml`, because it was part of released versions (e.g. 0.4.4). Run `devtools::test()` and `devtools::check()`, and verify that there are no errors or warnings

## Workflow follow-up

- Commit and push to `0.6.0` (pull request #91) when the user asks for it. Then check that the preview of the site contains `lgr-config-schema.json`.
- After #91 is merged, check that the published URL works.
- Archive this change after `fix-config-review-findings`.
