# Proposal

## Why

A review of the new config system against Python logging, Log4j2, Logback, NLog
and Serilog confirmed its overall design, but found gaps in replacing appenders,
in error messages and in validation. They should be fixed before lgr 0.6.0 is
released, while the config system can still be changed freely.

## What Changes

1. `load_config()` flushes the buffers of the appenders that it replaces, instead
   of leaving this to the garbage collector. Until now, buffered events were
   written at an unpredictable later time.
2. Errors from constructors contain the path of the component, and errors about
   unknown arguments do not contain the value. Until now, a misspelled
   `tokn: ${TOKEN}` printed the token.
3. `validate_config()` also reports classes that do not exist and arguments that
   the constructor does not have. It warns if a class cannot be checked because
   its package is not available.
4. `?config` explains that `${VAR}` is converted to a number or boolean even if it
   is quoted, and how to avoid that. The spec no longer requires a conversion to
   the type of the target argument, which was never implemented, and mentions that
   values such as `0012` stay strings.
5. `?load_config` mentions that a config that fails to load can leave new files behind.
6. Classes and functions without `pkg::` are only looked up in lgr, base R and the
   global environment, no longer in all loaded or attached packages. Until now,
   the same config could work or fail depending on which packages were loaded.
7. Errors about environment variables that are not set contain the config path, as
   the spec already requires.
8. Names of log levels in `threshold` and `flush_threshold` are accepted in any case.
   Until now, `LOG_LEVEL=DEBUG` was an error with the documented
   `threshold: ${LOG_LEVEL:-info}`, although `LGR_DEFAULT_THRESHOLD` accepts it.
9. A logger named `Root` or `ROOT` is an error that suggests `root`. Until now, it
   configured an unrelated logger, and the root logger kept its defaults.
10. The error for an empty config says that the config is empty.

Point 6 is stricter than the current state of the branch, but not a breaking
change for users, because the config system has not been released.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `config-loading`: buffered events of replaced appenders
- `config-validation`: classes, constructor arguments, constructor errors, misspelled
  `root` and empty configs
- `config-schema`: lookup of names without a package, case of thresholds
- `config-interpolation`: type coercion does not depend on the target

Point 7 needs no change of the specs, and point 5 is documentation only.

## Impact

- Code: `R/config.R`
- Documentation: `?config`, `?load_config`, `NEWS.md`
- Tests: `tests/testthat/test_load_config.R` and the `test_config_*.R` files
- `validate_config()` now loads the packages that a config refers to
- No new dependencies. lgrExtra needs no changes: its documentation already uses
  `lgrExtra::` in configs.
- The change is part of pull request #91 (branch `0.6.0`)
