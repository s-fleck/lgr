# Load or validate a logging config

`load_config()` configures all loggers as described by a config file.
Call it once at the start of a script. It is not meant to be used in
packages. `validate_config()` only checks a config, for example in a CI
pipeline. See
[config](https://s-fleck.github.io/lgr/reference/config.md) for the
format.

## Usage

``` r
load_config(x = NULL)

validate_config(x)
```

## Arguments

- x:

  a `character` scalar (the path to a YAML/JSON file, or a YAML/JSON
  string), or a `list` following the format described in
  [config](https://s-fleck.github.io/lgr/reference/config.md).

## Value

`load_config()` returns the root logger (invisibly).

`validate_config()` returns `TRUE` (invisibly) if `x` is valid, and
throws an informative error otherwise.

## Details

If `x` is `NULL`, `load_config()` applies the default config, which is
given by the option `lgr.default_config` or else the environment
variable `LGR_DEFAULT_CONFIG`. If there is none, it calls
[`basic_config()`](https://s-fleck.github.io/lgr/reference/basic_config.md),
so that the same script can run on a machine without a config. Unlike a
config,
[`basic_config()`](https://s-fleck.github.io/lgr/reference/basic_config.md)
only resets the root logger.

If a config is not valid or cannot be loaded for another reason, no
logger is modified. However, files of appenders may already have been
created at that point.

## What is checked

`validate_config()` checks the structure of a config, thresholds,
references to named components, whether all classes exist, and whether
their constructors have the given arguments. It does not create any
components, so it does not open files or connections. Disabled
components are not checked.

Only `load_config()` finds invalid values of arguments, such as a
directory that does not exist, and references to functions that do not
exist.

To check the classes, `validate_config()` loads the packages that they
belong to. If a package cannot be loaded, there is a warning and its
classes are not checked; `load_config()` fails in that case. Classes
that are defined in a script are only found if they exist in the global
environment of the session that calls `validate_config()`, which is
usually not the case in a CI pipeline.

## Examples

``` r
cfg <- list(
  loggers = list(
    root = list(
      threshold = "warn",
      appenders = list(class = "AppenderConsole")
    )
  )
)

validate_config(cfg)
load_config(cfg)
lgr$warn("a warning")
#> WARN  [20:14:53.484] a warning

# apply the default config, or else basic_config()
load_config()
```
