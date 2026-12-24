# Tasks

## 1. lgr: thresholds

- [x] 1.1 Treat `false` as `off` for `flush_threshold`, and validate `flush_threshold` of appenders. Verify with tests for `AppenderBuffer` with quoted and unquoted `off`, `on`, `eror` and an empty value
- [x] 1.2 Add `flush_threshold` to `appenderDef` in `inst/lgr-config-schema.json`, also accepting `null`, and mention it in `?config`, including that an empty `flush_threshold` disables flushing by level, while leaving out the key keeps the default of the appender. Verify with a JSON Schema validator that `false`, `error` and `null` are accepted and `true` is not

## 2. lgr: empty layouts and changelog

- [x] 2.1 Accept `null` in the definition `layoutRef` of `inst/lgr-config-schema.json`. Verify with a JSON Schema validator that an empty `layout` is accepted, and that a name and an inline definition still are
- [x] 2.2 Add one entry to `NEWS.md` following the `r-news-styleguide` skill, or extend the existing `load_config()` entry. Verify that the tests and `R CMD check` pass without errors or warnings

## 3. lgrExtra: preparation

- [x] 3.1 Create the branch `feat/config-support` from an up-to-date `origin/master` in `C:/src/r-pkgs/lgrExtra`. Verify that the working tree is clean and that the existing tests pass

## 4. lgrExtra: connections

- [x] 4.1 Accept a function for `conn` of `AppenderDbi` and `AppenderElasticSearch`. Verify with tests that the function is called exactly once, that logging to SQLite works, and that a function that returns something else is an error; use a mock for Elasticsearch
- [x] 4.2 Return the connection that `AppenderPool` checks out for its default layout. Verify with a test that the appender works with a pool with `maxSize = 1`
- [x] 4.3 Accept a function for `pool` of `AppenderPool`, keeping `close_on_exit = FALSE` as default. If `close_on_exit` is `TRUE` and the constructor fails, close a pool returned by the function. Verify with tests that the pool stays open by default, also after a failed constructor, and is closed in both cases with `close_on_exit = TRUE`
- [x] 4.4 Document `conn` and `pool` with a YAML example in the help pages, including when the function is called, `close_on_exit` for shared and dedicated connections and pools (`TRUE` by default for `AppenderDbi`, `FALSE` for `AppenderPool`), and that an unreachable database makes `load_config()` fail unless the appender has `enabled: false`. Add entries to `NEWS.md`. Verify that `man/` is regenerated with the roxygen2 version given in `DESCRIPTION`, without unrelated changes

## 5. lgrExtra: layouts, subjects and syslog

- [x] 5.1 Accept a named `list` for `col_types` and `syslog_levels`. Verify with tests that the result equals that of the `character` vector, including `DEBUG: [debug, trace]` and numeric levels such as `ERR: 200`; test the conversion for syslog without `rsyslog`
- [x] 5.2 Accept the name of one column for `serialized_cols`, and reject everything else that is not a named list of `Serializer` objects. Verify with tests that the column in SQLite contains exactly the custom fields and `rawMsg` as JSON, and that several names, a plain list and an unnamed list of serializers are errors
- [x] 5.3 Accept a format string in `$set_subject_layout()` of `AppenderDigest`. Verify with tests that the subject of an event is formatted with it, that a `Layout` still works, and that a number and a mapping are errors
- [x] 5.4 Document these arguments in the help pages and `NEWS.md`, including that serializers must inherit from `Serializer` and that a string for `subject_layout` is a format, not the name of a layout. For `serialized_cols`, document that the column receives `rawMsg` and all atomic custom fields, also those with a column of their own, but no list values, and which layouts do not have the argument. Include a YAML example with an explicit `LayoutSqlite` whose `col_types` contain that column. Add a section on config files to `README.Rmd` that also shows how to customise the Dynatrace layout. Verify that `README.md` is rebuilt and that the YAML in it passes `validate_config()`

## 6. Integration

- [x] 6.1 Add tests to lgrExtra that apply configs with `load_config()` for `AppenderDbi`, `AppenderPool`, `AppenderDynatrace` (mocked HTTP) and `AppenderSendmail` with a format string as `subject_layout`, skipped if lgr does not export `load_config()`. Also construct `AppenderElasticSearch`, `AppenderAWSCloudWatchLog`, `AppenderPushbullet`, `AppenderGmail` and `AppenderSyslog` from a config with mocked services, skipped only if a required package is not installed. Verify that they pass with lgr from the branch `0.6.0` and are skipped with the CRAN version
- [x] 6.2 Run `devtools::check()` for lgrExtra with both versions of lgr. Verify that there are no errors or warnings, and list the appenders that could not be tested against a real service

## Workflow follow-up

- Commit, push and open the lgrExtra pull request against `master` when the user asks for it. Merge only after approval, as a squash merge.
- Archive this change after review, and check that `NEWS.md` of lgr has an entry for it.
- Separate issues for lgrExtra: `max_nchar` of `SerializerJson` has no effect, and `LayoutPostgres`, `LayoutMySql`, `LayoutRjdbc` and `LayoutRjdbcDb2` have no `serialized_cols`.
