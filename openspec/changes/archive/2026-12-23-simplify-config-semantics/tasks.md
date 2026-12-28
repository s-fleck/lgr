# Tasks

## 1. Prerequisite

- [x] 1.1 In the change `extend-config-values-enabled-system-info`, move the modified requirement "Shipped JSON Schema for editors" from `specs/config-schema/spec.md` to `specs/config-validation/spec.md`, where the main spec has it. Verify that `openspec validate` no longer reports that archiving would be refused
- [x] 1.2 Archive `extend-config-values-enabled-system-info`. Verify that the main specs contain its requirements and that `openspec validate simplify-config-semantics` reports no missing headers

## 2. Remove inline code and `allow_code`

- [x] 2.1 Remove `code:`, `allow_code` and the `LayoutGlue` check from `R/config.R` and `R/Logger.R`; reject `{ code: ... }` for filters and `exception_handler` with an error that refers to `ref`. Verify with tests that `LayoutGlue` loads without restrictions, that `transform_event_names: { code: eventCode }` renames a field, and that `grep -rn allow_code R` finds nothing
- [x] 2.2 Update the function value parts of `inst/lgr-config-schema.json`, `?config` (including a statement that configs are trusted input) and the vignette, and replace `examples/04-safe-code-eval-gate` with an example for `ref:`. Verify that the example runs and the vignette builds

## 3. Complete logging state

- [x] 3.1 Reset all unlisted loggers including root in `apply_config()`, remove `disable_existing_loggers`, and warn if no logger has an `appenders` key. Verify with tests for all scenarios of "A config defines the complete logging state" and "Warning for configs without appenders"
- [x] 3.2 Remove `class` and `enabled` from logger definitions and rename the marker field used by `get_logger_glue()`. Verify with tests for "Existing logger objects stay valid" and "Removed keys are rejected"
- [x] 3.3 Accept unquoted `off` for every `threshold` in a config, and validate the thresholds of appenders, which are not checked so far. Let the JSON Schema accept `false` as threshold. Verify with tests for loggers and appenders, for `on` being rejected, and with a JSON Schema validator
- [x] 3.4 State in `?config` that lgr expects one complete config per deployment, and update the JSON Schema, `?config`, the vignette, `inst/configs/`, `examples/` and the test data accordingly. Verify that all bundled configs pass `validate_config()` and a JSON Schema validator, and that all example scripts run

## 4. Interpolation and errors

- [x] 4.1 Do not interpolate disabled components, named or inline. Verify with tests for both scenarios of "Disabled components are not interpolated", and replace the `${DYNATRACE_API_KEY:-}` workaround in `config_production_equivalent.yml`
- [x] 4.2 Add the file path to errors raised for configs read from a file. Verify with tests for a parsing, an interpolation, a validation and a constructor error

## 5. `load_config()`

- [x] 5.1 Add and export `load_config()`, remove `read_config()`, and reduce `Logger$config()` to `NULL` and plain lists, also for the root logger. Verify with tests for all scenarios of "Public config loading API"
- [x] 5.2 Use `load_config()` in `?config`, `?Logger`, the vignette, README, `examples/`, `inst/skills/SKILL.md` and `_pkgdown.yml`. Verify that `R CMD check` finds no undocumented or missing objects

## 6. Default config

- [x] 6.1 Set the log levels before reading `LGR_DEFAULT_THRESHOLD`, add one internal function that returns the valid default threshold, and use it in `.onLoad()`, `basic_config()` and `LoggerRoot$config()`, but not in `apply_config()`. Verify with tests for all scenarios of "Default threshold of the root logger" and "Values of the default threshold"; those about loading lgr run in a separate process
- [x] 6.2 Let `load_config()` without arguments apply the default config or else `basic_config()`, and remove everything that reads the default config from `.onLoad()`. Verify with tests for all scenarios of "Default config is only loaded on request"; run those that load lgr in a separate process, with a small test package that imports lgr instead of lgrExtra
- [x] 6.3 Document in `?lgr`, `?config`, the vignette, `inst/skills/SKILL.md` and `NEWS.md` that scripts call `lgr::load_config()` once at the start, that packages never do, that `LGR_DEFAULT_CONFIG` has no effect otherwise, and that the default threshold is meant for scripts without a config and has no effect on configs. Recommend `pkg::Class` for classes from other packages, and `${LOG_LEVEL:-info}` for changing the level from outside. Verify that no text claims that the default config is applied when lgr is loaded

## 7. Shipped examples and docs

- [x] 7.1 Attach `FilterInjectSystemInfo` to the appenders in `inst/configs/advanced.yaml`, because filters of the root logger do not apply to events of other loggers, and say so in `?FilterInjectSystemInfo`. Verify with a test that an event of a child logger has the injected fields
- [x] 7.2 Attach the buffer only once per event in `examples/02-multi-logger-hierarchy`, and make `inst/configs/production.*` work without an existing `logs/` directory. Verify by loading them in an empty directory and counting the logged events
- [x] 7.3 Correct references to the non-existent vignette `configuring-lgr` and the advice in `inst/skills/SKILL.md` to declare `class: LoggerGlue` and wrap errors. Verify that `grep -rn configuring-lgr R inst vignettes` finds nothing
- [x] 7.4 Rewrite the config entries in `NEWS.md` to describe the final state, following the `r-news-styleguide` skill, and list the changes of released behaviour named in design.md as breaking. Verify that no removed feature is mentioned as new

## 8. Integration

- [x] 8.1 Add `^openspec$` to `.Rbuildignore`, then run the full test suite, all examples and `R CMD check --as-cran`. Verify that there are no errors or warnings and no note about hidden files

## Workflow follow-up

- Archive this change after review.
- Afterwards, edit the `## Purpose` of the main specs `config-loading`, `config-interpolation` and `config-schema`, which mention removed features. Archiving does not change them.
- Consider a later change for checking class and argument names in `validate_config()`.
