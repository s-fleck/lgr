# Declarative Logger Configuration

lgr can be configured from a single YAML or JSON file (or an equivalent
R `list`) that describes the *entire* logger hierarchy: the root logger,
descendant loggers, and reusable named `layouts`, `filters` and
`appenders`. Use
[`load_config()`](https://s-fleck.github.io/lgr/reference/load_config.md)
to apply a config, and
[`validate_config()`](https://s-fleck.github.io/lgr/reference/load_config.md)
to check one without applying it.

## One config per deployment

lgr expects one complete config that describes the logging of a whole
project or deployment. **What is not in the config does not exist:** the
result of applying it does not depend on anything that was configured
before.

- Loggers that are not listed, including the root logger, are reset:
  they have no appenders, no filters, no threshold of their own, and
  they propagate. The threshold of the root logger is reset to `info`.

- Settings that a listed logger does not specify are reset to the same
  defaults.

- No appenders are added that the config does not contain. If no logger
  has an `appenders` key, nothing would be logged, so lgr warns. Use
  `appenders: []` if that is intended.

Existing logger objects are only reconfigured, never replaced, so
references to them (such as the `lg` object of a package) stay valid.

Appenders that are replaced are flushed, so that buffered events are
written before
[`load_config()`](https://s-fleck.github.io/lgr/reference/load_config.md)
returns. This does not apply to appenders with `flush_on_exit: false`.
If an appender cannot be flushed, there is a warning, and the new config
is applied nevertheless.

Applying a second config replaces the first one. To combine several
configs, for example a default and one per environment, merge them as R
lists (e.g. with
[`utils::modifyList()`](https://rdrr.io/r/utils/modifyList.html) or the
config package) and pass the result to
[`load_config()`](https://s-fleck.github.io/lgr/reference/load_config.md).
If only a few values differ, environment variables are usually enough
(see below).

## Applying a config

Scripts call
[`lgr::load_config()`](https://s-fleck.github.io/lgr/reference/load_config.md)
**once at the start**, either with a config or without arguments to use
the default config. The default config is given by the option
`lgr.default_config` or else the environment variable
`LGR_DEFAULT_CONFIG`. These have no effect unless
[`load_config()`](https://s-fleck.github.io/lgr/reference/load_config.md)
is called without arguments; just loading lgr does not read them.

Packages should never call
[`load_config()`](https://s-fleck.github.io/lgr/reference/load_config.md),
especially not in `.onLoad()`: logging is configured by the user of a
package, and packages that depend on lgr may not be loadable at that
point.

The default threshold (option `lgr.default_threshold` or environment
variable `LGR_DEFAULT_THRESHOLD`) is meant for scripts that use lgr
without a config. It has no effect on configs. To change the level of a
config from outside, use `threshold: ${LOG_LEVEL:-info}`.

## Top-level structure

A config is a mapping with the following keys, all of which are
optional:

- `version`: must be `1`, which is also the default.

- `layouts`, `filters`, `appenders`: mappings from a name of your choice
  to a component definition.

- `loggers`: a mapping from logger name to logger definition. `root` is
  the root logger, names separated by `/`, such as `app/db`, are its
  descendants.

- `$schema`: the JSON Schema for editors, see
  [`config_schema_file()`](https://s-fleck.github.io/lgr/reference/config_schema_file.md).
  It is ignored by lgr.

## Example configs

lgr comes with example configs in the directory
`system.file("configs", package = "lgr")`:

- `minimal.yaml`: the smallest useful config, for a first try.

- `production.yaml`: a starting point for real projects that logs to the
  console and to a JSON file.

- `advanced.yaml`: toggles, functions and injected values.

To copy one into your project, use
`file.copy(system.file("configs", "production.yaml", package = "lgr"), "logging.yaml")`.

## Loggers

A logger definition supports `threshold`, `appenders`, `filters`,
`propagate` and `exception_handler`. `appenders` and `filters` accept a
name, a component definition, or a list or mapping of these.

Use `threshold: off` to silence a logger. YAML reads an unquoted `off`
as `false`, so lgr treats `false` as `off` for every `threshold` and
`flush_threshold` in a config. Names of log levels are accepted in any
case, so that `threshold: ${LOG_LEVEL:-info}` also works if `LOG_LEVEL`
is `DEBUG`.

Whether a logger is a
[LoggerGlue](https://s-fleck.github.io/lgr/reference/LoggerGlue.md) is
not part of the config, but decided by the code that logs, because the
class must match how the log messages are written (`"{x}"` or `"%s"`).
If a config is applied before a package calls
[`get_logger_glue()`](https://s-fleck.github.io/lgr/reference/get_logger.md),
the logger keeps the settings from the config.

## Components

A component definition is a mapping with a `class`, such as
`AppenderConsole`. The remaining keys are passed on as arguments to the
constructor of that class. For classes from other packages, use
`pkg::Class` (e.g. `lgrExtra::AppenderDynatrace`), so that the package
is loaded if necessary. Classes without `pkg::` are only looked up in
lgr, base R and the global environment, even if other packages are
attached.

For appenders with a buffer, `flush_threshold` is the level that
triggers flushing. Use `flush_threshold: off` or leave the value empty
to disable flushing by level. If the key is left out, the default of the
appender applies.

Components can be defined in the sections `layouts`, `filters` and
`appenders` and referenced by name, or defined inline where they are
used. All references to a named component share the same object.

Set `enabled: false` to disable a component. It is not created, and
references to it are dropped. Together with environment variables, this
can be used to toggle appenders: `enabled: ${METRICS_ENABLED:-false}`.
The other environment variables that a disabled component refers to do
not have to be set.

## Relative paths

Relative paths refer to the working directory, not to the directory of
the config file.
[AppenderFile](https://s-fleck.github.io/lgr/reference/AppenderFile.md)
uses the path as it is given for every write, so a relative path follows
the working directory at the time of writing, also after a later
[`setwd()`](https://rdrr.io/r/base/getwd.html). Use absolute paths if
the working directory may change or is not known, for example in
scheduled jobs. The directory of a log file must exist.

## Functions

Functions are given by name: `{ ref: name }` or `{ ref: "pkg::name" }`.
Like classes, functions without `pkg::` are only looked up in lgr, base
R and the global environment.

This works for filters, `exception_handler` and all constructor
arguments of components (e.g. `transform_event` of
[LayoutJson](https://s-fleck.github.io/lgr/reference/LayoutJson.md)).
For `exception_handler`, the name alone is enough. For filters, a name
alone refers to an entry of the section `filters`, and for constructor
arguments it is an ordinary string. If a config is supplied as an R
`list`, it can also contain functions.

A mapping is only treated as a function if `ref` is its only key.

## Environment variables

Strings may contain `${VAR}` or `${VAR:-default}`; the default is used
if `VAR` is unset or empty. Use `$${...}` for a literal `${...}`. If a
value consists only of a variable, it is converted to a number or
boolean if possible, so that `size: ${SIZE}` behaves like
`size: 1048576`. Numbers that would be changed by the conversion (e.g.
`0012` or `2026.10`) stay `character`. Substituted values are not
interpolated again.

The conversion also applies if the variable is quoted: `"${ID}"` becomes
a number if `ID` is `12345`. If you need a string, add text to the
variable (e.g. `./${FILE}`), or supply the config as an R `list` that
contains `Sys.getenv("ID")`.

## Security

Configs are **trusted input**, like R scripts. They can create objects
of any class from any installed package and refer to any function, and
layouts such as
[LayoutGlue](https://s-fleck.github.io/lgr/reference/LayoutGlue.md)
evaluate R code. Do not load configs from sources that you would not run
a script from.

## See also

[`load_config()`](https://s-fleck.github.io/lgr/reference/load_config.md),
[`config_schema_file()`](https://s-fleck.github.io/lgr/reference/config_schema_file.md),
[Logger](https://s-fleck.github.io/lgr/reference/Logger.md),
[`vignette("lgr", package = "lgr")`](https://s-fleck.github.io/lgr/articles/lgr.md)

## Examples

``` r
cfg <- "
appenders:
  console:
    class: AppenderConsole
    threshold: ${LOG_LEVEL:-info}

loggers:
  root:
    appenders: console
  noisy:
    threshold: off
"

if (requireNamespace("yaml")) {
  load_config(cfg)
  lgr$info("hello")
  get_logger("noisy")$fatal("this is not logged")
}
#> INFO  [20:17:28.156] hello

# reset to default config
get_logger("noisy")$config(NULL)
basic_config()
#> <LoggerRoot> [info] root
#> 
#> appenders:
#>   console: <AppenderConsole> [all] -> console
```
