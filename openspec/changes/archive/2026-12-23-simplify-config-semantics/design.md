# Design

## Context

See proposal.md for the motivation. Relevant current state:

- `.onLoad()` applies the default config, then always overwrites the root
  threshold with `lgr.default_threshold`. That option is always set, because the
  environment variable has the fallback 400. `basic_config()` ignores it.
- While lgr is being loaded, R refuses to load packages that import lgr ("cyclic
  namespace dependency").
- `Logger$config()` accepts five kinds of input and tells declarative lists from
  plain ones by their key names.

## Goals / Non-Goals

**Goals:**

- One rule for the result of applying a config, without flags
- Less code and fewer concepts than now

**Non-Goals:**

- Checking class and argument names in `validate_config()`. Useful, but can be
  added later without breaking anything.
- Colours for console layouts defined in a config
- Environment sections, file inheritance, live reload, class allowlists
- Removing the named `layouts` and `filters` sections. They follow the same rule
  as `appenders`, and JSON has no other means of reuse.

## Decisions

### What is not in the file does not exist

The expected use is one config file that describes the logging of a whole project
or deployment. Unlisted loggers, including root, are therefore reset with
`$config(NULL)`, which keeps logger objects and package references valid.

A config that forgets appenders would silence everything without notice. So
validation warns if no logger has an `appenders` key. `appenders: []` and disabled
appenders are explicit and do not warn. It is a warning rather than an error, so
that a config that only sets thresholds can still be loaded.

`load_config(x)` does not involve `basic_config()`, which is meant for quick setups
in scripts and interactive use. The only exception is `load_config()` without
arguments if no default config is set.

*Alternatives:* leave unlisted loggers alone, as now (the result then depends on
what ran before). Give root a console appender unless the config says otherwise
(adds output that is not visible in the file, and duplicates events of loggers
that have their own console appender).

### `threshold: off` instead of `enabled` for loggers

`off` already exists as a threshold, and child loggers inherit it. YAML reads
unquoted `off` as `FALSE`, so `FALSE` is converted to `"off"` for keys named
`threshold`, before validation. This is limited to configs;
`standardize_threshold()` is not changed.

### No `class` for loggers

Loggers created by a config are plain `Logger`s that are marked as created by a
config (the existing private field `.class_undecided`, renamed to
`.created_by_config`). `get_logger_glue()` upgrades marked loggers and keeps
their settings.

### Trusted configs

`code:`, `allow_code` and the `LayoutGlue` check are removed. `ref:` remains
because YAML cannot contain functions. A mapping counts as a function reference
only if its single key is `ref`. For `{ code: ... }` in filter and
`exception_handler` positions, the error message points to `ref`.

### `load_config()` next to `Logger$config()`

`load_config(x)` runs read, interpolate, validate, resolve and apply.
`validate_config(x)` runs the first three. `Logger$config()` keeps `NULL` and
plain lists, for the root logger as well: `$config()` always configures a single
logger, `load_config()` always all of them. Anything else is an error that refers
to `load_config()`. Forwarding file paths from `lgr$config()` was rejected, because
the scope of the method would then depend on the type of its argument.
`read_config()` is removed; to combine configs, merge R lists before passing them
to `load_config()`.

### The default config needs an explicit `load_config()`

While lgr is being loaded, packages that import lgr cannot be loaded, so a config
applied in `.onLoad()` can never use lgrExtra. Once `lgr::load_config()` runs,
loading has finished and the problem does not exist.

`.onLoad()` therefore always calls `basic_config()` and does not read
`lgr.default_config` or `LGR_DEFAULT_CONFIG`. `load_config(x = NULL)` looks them up
when it is called, the option first. Because the call is explicit, errors are
raised instead of being turned into warnings. Without a default config,
`basic_config()` is applied, so that the same script runs on a development
machine.

*Alternatives, both prototyped:* defer the config until lgr is attached or the
first event is logged (changes made by the user before that are overwritten); apply
it on first access by making `lgr` an active binding (works, but is hidden
behaviour, and events logged while lgrExtra is being loaded still go to the
console). Applying simple configs automatically and requiring the call only for
others was rejected: adding an appender to a file could then require a code change.

### One meaning for the default threshold

The purpose of the default threshold is to change the level of scripts that use
lgr without a config, without editing them. Configs ignore it, even if they do not
set the root threshold. Otherwise, the same file could behave differently on two
machines. To change the level of a deployment from outside, a config can use
`threshold: ${LOG_LEVEL:-info}`, which is visible in the file.

A single internal function returns the validated option, or 400 with a warning if
it is invalid. `.onLoad()`, `basic_config()` and `LoggerRoot$config()` use it
instead of reading the option. `apply_config()` uses 400 for a root logger without
a threshold, also after resetting it. The default of the
`threshold` argument of `basic_config()` changes from `"info"` to `NULL`, meaning
the default threshold.

Level names in the environment variable are rejected at the moment, because
`.onLoad()` reads it before the option `lgr.log_levels` is set. The log levels are
set first instead.

*Alternative:* let the variable override the default config, as documented now.
Rejected: it contradicts its name and the rule that the file describes the logging.

### Interpolation of disabled components

When interpolating a mapping with a `class`, `enabled` is interpolated first. If
the result is `FALSE`, the definition is reduced to `class` and `enabled`. Later
stages need no special treatment.

## Risks / Trade-offs

- [Packages that configure their own loggers lose the settings] → Documented in
  NEWS and `?config`. The skill already tells package authors not to do that.
- [A script without `load_config()` ignores `LGR_DEFAULT_CONFIG` without notice] →
  Events still go to the console. Say so prominently in NEWS, `?lgr`, `?config` and
  the vignette.
- [Calling `load_config()` in `.onLoad()` of a package can bring back the cyclic
  dependency] → Document that only scripts call it, never packages.
- [`load_config()` without a default config only resets root, unlike a config] →
  Intended, as it is called at the start of a script. Mention it in `?load_config`.

## Migration Plan

`NEWS.md` describes the final state of the config system for 0.6.0 instead of the
intermediate steps. Three changes affect released behaviour and are listed as
breaking: the input accepted by `Logger$config()`, the default config not being
applied automatically, and the default threshold not overriding a config.
