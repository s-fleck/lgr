# A Fully Featured Logging Framework for R

For details please refer to
[`vignette("lgr", package = "lgr")`](https://s-fleck.github.io/lgr/articles/lgr.md).

## Configuration

When lgr is loaded, the root logger logs to the console. To use a config
file (see [config](https://s-fleck.github.io/lgr/reference/config.md)),
call
[`lgr::load_config()`](https://s-fleck.github.io/lgr/reference/load_config.md)
once at the start of a script. Packages should never do that. The option
`lgr.default_config` and the environment variable `LGR_DEFAULT_CONFIG`
have no effect without that call.

## Options

You can also set these options in your `.Rprofile` to make them
permanent. Some options can also be set via environment variables (The
environment variables are only used if the option is not set manually
from R).

- `lgr.colors`:

  a `list` of `functions` used for coloring the log levels in console
  output. Usually these will be functions from the package **crayon**

- `lgr.log_levels`:

  A named `integer` vector of log levels that are known to lgr for
  labeling, setting thresholds, etc... . Instead of modifying this
  option manually use
  [`add_log_levels()`](https://s-fleck.github.io/lgr/reference/get_log_levels.md)
  and
  [`remove_log_levels()`](https://s-fleck.github.io/lgr/reference/get_log_levels.md)

- `lgr.default_threshold`:

  `character` or `integer` scalar. The minimum [log
  level](https://s-fleck.github.io/lgr/reference/get_log_levels.md) that
  should be processed by the root logger in scripts that use lgr without
  a config, unless they set a threshold themselves. Defaults to the
  value of the environment variable `LGR_DEFAULT_THRESHOLD` if it is
  set, or else to `400` (`"info"`). This has no effect on configs. To
  change the level of a config from outside, use
  `threshold: ${LOG_LEVEL:-info}` in the config.

- `lgr.default_config`:

  The config that
  [`load_config()`](https://s-fleck.github.io/lgr/reference/load_config.md)
  applies if it is called without arguments: a path to a YAML/JSON file,
  a `character` scalar containing YAML/JSON, or a `list`. See
  [config](https://s-fleck.github.io/lgr/reference/config.md) for
  details. If this is not set, the environment variable
  `LGR_DEFAULT_CONFIG` is used.

- `lgr.suspend_logging`:

  `TRUE` or `FALSE`. Suspend all logging for all loggers. Defaults to
  the `TRUE` if the environment variable `LGR_SUSPEND_LOGGING` is set to
  `"TRUE"`. Instead of modifying this option manually use
  [`suspend_logging()`](https://s-fleck.github.io/lgr/reference/suspend_logging.md)
  and
  [`unsuspend_logging()`](https://s-fleck.github.io/lgr/reference/suspend_logging.md)

- `lgr.user`:

  a `character` scalar. The default username for
  [`lgr::get_user()`](https://s-fleck.github.io/lgr/reference/system_infos.md).

## See also

Useful links:

- <https://s-fleck.github.io/lgr/>

- Report bugs at <https://github.com/s-fleck/lgr/issues/>

## Author

**Maintainer**: Stefan Fleck <stefan.b.fleck@gmail.com>
([ORCID](https://orcid.org/0000-0003-3344-9851))

Authors:

- Stefan Fleck <stefan.b.fleck@gmail.com>
  ([ORCID](https://orcid.org/0000-0003-3344-9851))
