# Proposal

## Why

A design review of the (unreleased) config system showed that a config file does
not fully determine how lgr logs: settings of earlier configs survive,
`enabled: false` does not silence a logger, and `LGR_DEFAULT_CONFIG` ignores the
root threshold of the file and cannot use appenders from lgrExtra. These
semantics are hard to change after 0.6.0 is released, so they should be fixed
first.

## What Changes

- **BREAKING** A config defines the complete logging state: loggers that are not
  listed, including root, are always reset. lgr expects one complete config file
  per deployment; combining several is up to the user.
- Warn if a config attaches no appenders to any logger, because nothing would be
  logged.
- **BREAKING** Remove `disable_existing_loggers`, and `enabled` for loggers.
  `threshold: off` (also unquoted) is the way to silence a logger.
- **BREAKING** Remove `class` from logger definitions. A config never replaces
  an existing logger object. Whether a logger uses glue is decided by the code
  that logs.
- **BREAKING** Remove inline R code (`code:`) and the `allow_code` argument.
  Config files are trusted input, like R scripts. Functions are given by name
  (`ref:`), or as functions in a config supplied as an R list. `LayoutGlue`
  can be used without restrictions.
- Add `load_config()` to apply a config to the whole logger hierarchy.
  **BREAKING** `Logger$config()` only accepts `NULL` or a list of settings for
  that logger; `lgr$config("file.yaml")` is an error that refers to it.
  Remove `read_config()`; `validate_config()` stays.
- **BREAKING** The default config (`LGR_DEFAULT_CONFIG`, `lgr.default_config`) is
  only applied by calling `load_config()` without arguments, once at the start of
  a script. Loading lgr does not read it anymore. This makes appenders from
  packages that depend on lgr, such as lgrExtra, usable in a default config, and
  a broken config an error instead of a warning.
- **BREAKING** `LGR_DEFAULT_THRESHOLD` and `lgr.default_threshold` change the
  threshold of scripts that use lgr without a config, also if they call
  `basic_config()`. They have no effect on configs.
- Fix `LGR_DEFAULT_THRESHOLD` for level names such as `debug`, which are rejected
  so far, and lgr failing to load if `lgr.default_threshold` is invalid.
- Components with `enabled: false` do not need the environment variables that
  the rest of their definition refers to.
- Errors in a config file name the file.
- Correct the bundled configs, examples, skill and documentation.

Features marked as breaking are unreleased, except for passing file paths and
lists to `Logger$config()`, the automatic use of the default config, and the
default threshold overriding it. These were part of the experimental config system
of earlier versions.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `config-loading`: `load_config()`, complete-state semantics, default config,
  removal of the code evaluation gate, component toggle
- `config-schema`: removed keys, `threshold: off`, function-valued keys without
  inline code
- `config-validation`: removed keys, JSON Schema, file names in errors
- `config-interpolation`: disabled components are not interpolated, no special
  handling of code payloads

## Impact

- Code: `R/config.R`, `R/Logger.R`, `R/get_logger.R`, `R/lgr-package.R`,
  `inst/lgr-config-schema.json`. Net reduction of code.
- API: `load_config()` is added, `read_config()` is removed, `Logger$config()`
  loses `allow_code`.
- Docs: `?config`, `vignettes/lgr.Rmd`, `inst/skills/SKILL.md`, `inst/configs/`,
  `examples/`, `NEWS.md`, `_pkgdown.yml`
- Packages that configure their own loggers lose these settings when a config is
  applied. lgr already advises packages not to do that.
- Depends on `extend-config-values-enabled-system-info` being archived first,
  because this change modifies requirements that it adds.
