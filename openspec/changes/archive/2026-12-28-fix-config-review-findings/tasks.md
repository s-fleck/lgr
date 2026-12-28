# Tasks

The working tree already contains uncommitted edits of `R/config.R` and
`man/config.Rd` about `LoggerGlue`. Keep them.

## 1. Lookup and paths

- [x] 1.1 Look up classes and functions without `pkg::` only in lgr, base R and the global environment, and refer to `pkg::ClassName` in the error for unknown classes. Verify with tests for a class and a function of a loaded and of an attached package, in the global environment and in base R, and that the existing config tests pass
- [x] 1.2 Add the config path to errors about environment variables that are not set. Verify with tests for a named component, a logger setting and an element of a list, and that a config file is still named in the error
- [x] 1.3 Describe the lookup in the sections "Components" and "Functions" of `?config`. Verify that `man/` is regenerated without unrelated changes

## 2. Validation

- [x] 2.1 Report classes that do not exist, except for disabled components. Verify with tests for a misspelled class, a class missing from an installed package and a disabled component, and that validating an `AppenderFile` creates no file
- [x] 2.2 Report arguments that the constructor does not have, with a suggestion and without the value. Verify with tests for a misspelled argument, a misspelled argument with a secret from an environment variable (with `validate_config()` and `load_config()`), an inherited constructor, a class without a constructor and `FilterInject`, and that all files in `inst/configs/` are valid
- [x] 2.3 Warn in `validate_config()` about packages that cannot be loaded. Verify with tests that the rest of the config is still checked, that there is no warning for disabled components, and that `load_config()` fails without the additional warning
- [x] 2.4 Describe in `?load_config` what `validate_config()` checks, what only `load_config()` finds, that packages are loaded, and that classes defined in a script are only found if they exist where `validate_config()` runs. Verify that `man/` is regenerated

- [x] 2.5 Accept thresholds in any case. Verify with tests for `threshold` of loggers and appenders, `flush_threshold`, `${LOG_LEVEL}` set to `DEBUG`, `OFF`, an unknown level and a custom level with uppercase letters. Mention it in `?config`
- [x] 2.6 Reject logger names that differ from `root` only in case, and give a clear error for empty configs. Verify with tests for `Root` and `ROOT`, an empty file, a file with only comments and `load_config()` with such a file, after which no logger is modified

## 3. Constructor errors

- [x] 3.1 Add the path to errors of constructors and to the errors for entries that are not appenders or filters, with an index for inline entries. Verify with tests for a named appender, an inline appender in a list, a nested layout, whose own path must appear only once, and `class: LayoutFormat` as an appender and as a filter
- [x] 3.2 Mention in `?load_config` that no logger is modified if a config cannot be loaded, but that files of appenders may already have been created. Verify that `man/` is regenerated

## 4. Replaced appenders

- [x] 4.1 Flush the replaced appenders after the new config is applied. Verify with tests, without calling `gc()`, for a buffer with a file, nested buffers, `flush_on_exit: false`, an empty buffer, a flush that fails next to one that works, a failing appender shared by two loggers, two outer buffers that share an inner one, and an invalid config, after which the buffer is unchanged
- [x] 4.2 Describe this in the section "One config per deployment" of `?config`. Verify that `man/` is regenerated

## 5. Conversion of environment variables

- [x] 5.1 Explain in `?config` that a value that consists only of `${VAR}` is converted even if it is quoted, and that a string can be ensured by adding text (e.g. `./${FILE}`) or by using `Sys.getenv()` in an R `list`. Verify with tests that a quoted reference to `12345` gives a number, that `0012` stays a string, and that both workarounds give a string

## 6. Integration

- [x] 6.1 Extend the existing entries for `load_config()` and `validate_config()` in `NEWS.md` following the `r-news-styleguide` skill, instead of adding fixes for unreleased behaviour. Verify that there is no new entry for this change
- [x] 6.2 Run `devtools::test()` and `devtools::check()`. Verify that there are no errors or warnings, and that the tests of lgrExtra pass with this version of lgr

## Workflow follow-up

- Commit and push to `0.6.0` (pull request #91) when the user asks for it.
- The test "a default config can use a package that imports lgr", which failed in the Windows check of #91, was fixed together with this change (in the test helper `run_r()`).
- Archive this change after review.
