# Design

## Context

See proposal.md for the motivation. All changes are in `R/config.R`, where
`load_config()` works in three steps: `prepare_config()` reads, interpolates and
validates, `resolve_config()` constructs all components, and `apply_config()`
modifies the loggers. Observed behaviour that shapes the design:

- `apply_config()` drops the old appenders without flushing them. Their finalizers
  flush them when the garbage collector runs.
- Appenders have no method to close them. Connections are closed by finalizers.
- The digest appenders of lgrExtra set `flush_on_exit` to `FALSE`, and their
  `$flush()` cannot handle an empty buffer.
- `do.call(ctor$new, args)` with an unknown argument gives the R error
  `unused argument (treshold = "info")`, which contains the value.
- `AppenderMemory`, `AppenderTable`, `FilterInject` and `FilterInjectSystemInfo` are
  the only classes of lgr whose constructors have `...`.

## Goals / Non-Goals

**Goals:**

- Mistakes in a config are found by `validate_config()` where that is possible
  without constructing components.

**Non-Goals:**

- Closing connections of replaced appenders. This would need a new method for all
  appenders, including those of lgrExtra.
- Flushing in `Logger$config(NULL)`, `$set_appenders()` and `basic_config()`. They
  keep their current behaviour, also when `load_config()` calls `basic_config()`
  because there is no default config.
- Checking in `validate_config()` whether functions given by `ref` exist, or
  whether argument values are valid. `load_config()` reports both.
- A syntax that prevents the conversion of `${VAR}`. It would be one more thing to
  learn for a rare case.
- Includes and reloading a config when the file changes. Configs can be merged as
  lists.
- Hiding values in messages that constructors write themselves, such as
  `` `file` must be character scalar, not: `12345` ``. lgr cannot know which part of
  such a message is a value.

## Decisions

### Flush after the new config is applied

`apply_config()` collects the appenders of all loggers first, then modifies the
loggers, then flushes the collected appenders. This is the order of Log4j2, which
stops no appender until the new configuration is active. A flush that fails cannot
leave loggers half configured, and becomes a warning. R is single-threaded, so no
event can be logged between the two steps, and the order of events is preserved.

An appender is flushed if it is an `AppenderMemory` (the base class of all buffering
appenders), `flush_on_exit` is `TRUE` and its buffer is not empty. Then the same is
done for its own `appenders`, even if flushing it failed. The outer buffer comes
first because it writes to the inner ones.

An appender whose flush failed is remembered and not flushed again, because several
loggers can share it. Otherwise there would be repeated warnings, timeouts and
duplicate events. Appenders that were flushed successfully are not skipped: an inner
buffer has to be flushed again after another outer buffer has written to it.

Alternatives: flushing before the loggers are modified, where an error would have to
abort `load_config()` or be ignored; calling `gc()`, which is slow and does nothing
if something else refers to the appender.

### Check arguments by name before constructing

A helper returns the argument names of a constructor: the formals of `initialize`,
or of the closest parent class that has one. A class without any `initialize`
accepts no arguments. If the names contain `...`, nothing is checked. Names must
match exactly; R's partial matching is not supported in configs.

`load_config()` runs the same validation, so R's error with the value is never
reached for these classes.

### Unavailable packages

The validator collects packages that cannot be loaded instead of reporting them as
errors. `validate_config()` turns them into one warning. `load_config()` does not
warn, because constructing the component fails with an error that names the package.

Alternative: an error in both cases. Then a config for production could not be
checked on a machine without, for example, lgrExtra.

### Constructor errors

Only the call of the constructor is wrapped, so that a nested component is reported
with its own path and not also with the path of its parent. The new error has no
call. Entries of `appenders` and `filters` get the same indexed paths as in
validation, e.g. `loggers.app.appenders[1]`. The checks that every entry is an
`Appender` or a valid filter also get the path.

### Lookup of names without a package

Classes and functions use the same lookup: the namespace of lgr, the base
environment and the global environment, each without its parents. This replaces the
search through all loaded namespaces and also excludes attached packages, because a
config that relies on `library()` calls in the script has the same problem.

Alternative: an error only if a name is ambiguous. The config would still depend on
which packages happen to be loaded.

### Paths of missing variables

`interpolate_config()` passes the path down while it walks through the config, using
the names of the keys, and for elements without a name the same index as validation,
which starts at 0, e.g. `appenders.logfile.file` or `loggers.app.appenders[1].file`. The first missing variable is reported, as before.

### Thresholds in any case

`normalize_thresholds()` already translates `false` to `off` between interpolation
and validation. It also converts a name to lowercase there, but only if the name is
not a valid threshold and its lowercase form is. Custom levels with uppercase letters
keep working, and errors show what the user wrote.

`Logger$set_threshold()` and the other functions of lgr stay case-sensitive. In R code
a wrong name is noticed at once, while configs get values from the environment. The
`level` of `FilterForceLevel` is not a threshold and also stays as it is.

## Risks / Trade-offs

- [`load_config()` takes longer if a replaced appender has to send many events to a
  slow destination] → The events would be sent anyway, only later.
- [If a flush fails, the events stay in the buffer and the finalizer tries again. An
  appender that writes to several destinations can then write events twice] → This
  is preferred to losing events, and the warning tells the user.
- [`validate_config()` runs the `.onLoad()` of the packages that a config uses] →
  Document it. Configs are trusted input.
- [`validate_config()` rejects classes that a script defines in the global
  environment, if it runs where the script does not, such as in CI] → Document it.
  A misspelled class cannot be distinguished from one that is defined elsewhere.
- [Configs written for the development version may use classes of lgrExtra without
  `lgrExtra::`] → The error says to use `pkg::ClassName`.
