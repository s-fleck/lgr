# Tasks

## 1. lgr: thresholds

- [ ] 1.1 Treat `false` as `off` for `flush_threshold`, and validate `flush_threshold` of appenders. Verify with tests for `AppenderBuffer` with quoted and unquoted `off`, `on`, `eror` and an empty value
- [ ] 1.2 Add `flush_threshold` to `appenderDef` in `inst/lgr-config-schema.json`, also accepting `null`, and mention it in `?config`. Verify with a JSON Schema validator that `false`, `error` and `null` are accepted

## 2. lgr: additional layout arguments

- [ ] 2.1 Validate and resolve appender arguments ending in `_layout` like `layout`. Verify with tests for all scenarios of "Additional layout arguments of appenders" and "Validation of additional layout arguments", using an R6 class defined in the test
- [ ] 2.2 Add these arguments to `inst/lgr-config-schema.json`, `?config` and the vignette. Verify with a JSON Schema validator that an inline definition and a name are accepted and that a number is not, and that the vignette builds
- [ ] 2.3 Add one entry to `NEWS.md` following the `r-news-styleguide` skill, or extend the existing `load_config()` entry. Verify that the tests and `R CMD check` pass without errors or warnings

## 3. lgrExtra: preparation

- [ ] 3.1 Create the branch `feat/config-support` from an up-to-date `origin/master` in `C:/src/r-pkgs/lgrExtra`. Verify that the working tree is clean and that the existing tests pass

## 4. lgrExtra: connections

- [ ] 4.1 Accept a function for `conn` of `AppenderDbi` and `AppenderElasticSearch`. Verify with tests that the function is called exactly once, that logging to SQLite works, and that a function that returns something else is an error; use a mock for Elasticsearch
- [ ] 4.2 Return the connection that `AppenderPool` checks out for its default layout. Verify with a test that the appender works with a pool with `maxSize = 1`
- [ ] 4.3 Accept a function for `pool` of `AppenderPool`, with `close_on_exit = TRUE` as default in this case, and close the pool if the constructor fails. Verify with tests for both, and that a pool passed as object is still left open
- [ ] 4.4 Document `conn` and `pool` with a YAML example in the help pages, and add entries to `NEWS.md`. Verify that `man/` is regenerated with the roxygen2 version given in `DESCRIPTION`, without unrelated changes

## 5. lgrExtra: layouts and syslog

- [ ] 5.1 Accept a named `list` for `col_types` and `syslog_levels`. Verify with tests that the result equals that of the `character` vector, including `DEBUG: [debug, trace]`; test the conversion for syslog without `rsyslog`
- [ ] 5.2 Accept column names for `serialized_cols`, and reject everything that is not a `Serializer`. Verify with tests that custom fields arrive as JSON in SQLite and that a plain list is an error
- [ ] 5.3 Document both in the help pages and `NEWS.md`, and add a section on config files to `README.Rmd` that also shows how to customise the Dynatrace layout. Verify that `README.md` is rebuilt and that the YAML in it passes `validate_config()`

## 6. Integration

- [ ] 6.1 Add tests to lgrExtra that apply configs with `load_config()` for `AppenderDbi`, `AppenderPool`, `AppenderDynatrace` (mocked HTTP) and `AppenderSendmail` with `subject_layout`, skipped if lgr does not export `load_config()`. Verify that they pass with lgr from the branch `0.6.0` and are skipped with the CRAN version
- [ ] 6.2 Run `devtools::check()` for lgrExtra with both versions of lgr. Verify that there are no errors or warnings, and list the appenders that could not be tested against a real service

## Workflow follow-up

- Commit, push and open the lgrExtra pull request against `master` when the user asks for it. Merge only after approval, as a squash merge.
- Archive this change after review, and check that `NEWS.md` of lgr has an entry for it.
- Separate issues for lgrExtra: `max_nchar` of `SerializerJson` has no effect, and `LayoutPostgres`, `LayoutMySql` and `LayoutRjdbc` have no `serialized_cols`.
