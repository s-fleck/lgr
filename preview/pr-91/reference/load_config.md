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

A config is checked before it is applied. If it is not valid, no logger
is modified.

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
#> WARN  [22:36:20.699] a warning

# apply the default config, or else basic_config()
load_config()
```
