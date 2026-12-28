# config-loading

## Purpose

Defines how lgr configurations are loaded and applied to the live logger
hierarchy: `load_config()` and its relation to `Logger$config()`, supported input
formats and parser selection, the rule that a config defines the complete logging
state, the default config and the default threshold, disabling of components, and
the atomicity guarantee for applying a config.

## Requirements

### Requirement: Public config loading API

`load_config()` SHALL apply a config to the whole logger hierarchy. It SHALL
accept a file path, a YAML/JSON string, or an R `list` following the schema, and
SHALL return the root logger invisibly. `Logger$config()` SHALL configure a single
logger, including the root logger, and accept only `NULL` or a named list of
settings.

#### Scenario: Apply config from a file path

- **WHEN** `load_config("path/to/lgr.yaml")` is called with a valid config file
- **THEN** the logger hierarchy SHALL be configured accordingly and the root
  logger SHALL be returned invisibly

#### Scenario: Apply config from a list

- **WHEN** `load_config(list(loggers = list(root = list(threshold = "warn"))))`
  is called
- **THEN** the root logger threshold SHALL be set to `warn`

#### Scenario: Declarative list passed to a single logger

- **WHEN** a list with the key `loggers` is passed to `$config()` of any logger
- **THEN** it SHALL fail with an error that refers to `load_config()`

#### Scenario: File path passed to a single logger

- **WHEN** `$config("lgr.yaml")` is called on any logger, including `lgr`
- **THEN** it SHALL fail with an error that refers to `load_config()`

#### Scenario: Reset with NULL

- **WHEN** `lgr$config(NULL)` is called
- **THEN** the target logger SHALL be reset to its default unconfigured state

### Requirement: YAML and JSON support with format detection

Config loading SHALL accept both YAML and JSON. When given a file path, the
format SHALL be detected by extension (`.json` → JSON; `.yaml`/`.yml` → YAML),
falling back to content sniffing when the extension is absent or ambiguous.
When given a string, the format SHALL be detected from its content. Parser
selection SHALL follow a defined precedence: JSON input SHALL be parsed with
`jsonlite` when it is installed, otherwise with `yaml` (JSON being valid YAML);
YAML input SHALL be parsed with `yaml`. The relevant parser package (`yaml`
and/or `jsonlite`) SHALL be an optional dependency, and a clear error SHALL be
raised if a required parser is not installed.

#### Scenario: Load a .json config

- **WHEN** a config is loaded from a file with a `.json` extension
- **THEN** it SHALL be parsed as JSON and applied

#### Scenario: Load a YAML string

- **WHEN** a multi-line YAML string is passed to `config()`
- **THEN** it SHALL be parsed as YAML and applied

#### Scenario: Missing parser package

- **WHEN** a YAML config is loaded but the `yaml` package is not installed
- **THEN** an informative error SHALL name the missing package

### Requirement: Atomic application

A configuration SHALL be fully parsed, interpolated, validated, and resolved
into objects BEFORE any change is made to the live logger hierarchy. If any
step fails, no logger SHALL be modified.

#### Scenario: Invalid config leaves hierarchy unchanged

- **WHEN** a config is applied that is valid except for one undefined appender
  reference
- **THEN** loading SHALL fail and every logger SHALL retain the exact state it
  had before the call

#### Scenario: Constructor error leaves hierarchy unchanged

- **WHEN** a component definition passes validation but its R6 constructor
  throws during instantiation
- **THEN** the error SHALL be surfaced and no logger SHALL have been modified

### Requirement: A config defines the complete logging state

The result of applying a config SHALL only depend on the config, not on earlier
configuration. All loggers that are not listed, including the root logger, SHALL
be reset to their unconfigured state. Settings that a listed logger does not
specify SHALL be reset to their defaults. No appender SHALL be attached that the
config does not contain.

#### Scenario: Unlisted logger is reset

- **WHEN** a config sets `mypkg` to threshold `trace` with `propagate: false`,
  and a second config that does not list `mypkg` is applied
- **THEN** `mypkg` SHALL have no threshold of its own, no appenders and no
  filters, and SHALL propagate

#### Scenario: Unlisted root logger is reset

- **WHEN** a config lists only `mypkg: { appenders: [file] }` and the root logger
  had a console appender before
- **THEN** the root logger SHALL have no appenders and threshold `info`

#### Scenario: Omitted settings of a listed logger are reset

- **WHEN** a config lists `root: { threshold: warn }` and the root logger had an
  appender before
- **THEN** the root logger SHALL have threshold `warn` and no appenders

### Requirement: Warning for configs without appenders

Applying or validating a config in which no logger has an `appenders` key SHALL
give a warning that nothing will be logged. The config SHALL still be applied.

#### Scenario: Only a threshold is set

- **WHEN** a config contains only `loggers: { root: { threshold: debug } }`
- **THEN** a warning SHALL say that the config attaches no appenders

#### Scenario: Silence is stated explicitly

- **WHEN** a config contains only `loggers: { root: { appenders: [] } }`
- **THEN** there SHALL be no warning

#### Scenario: All appenders are disabled

- **WHEN** the root logger lists one appender, and that has `enabled: false`
- **THEN** there SHALL be no warning

### Requirement: Existing logger objects stay valid

Applying a config SHALL NOT replace existing logger objects or change their
class, so that references held by packages remain valid. A logger that only
exists because of a config SHALL be upgraded by `get_logger_glue()` to a
`LoggerGlue` with the same settings.

#### Scenario: Reference held by a package

- **WHEN** a package holds a reference to its `LoggerGlue` `mypkg`, and a config
  is applied, whether or not it lists `mypkg`
- **THEN** the reference SHALL still be usable and SHALL be a `LoggerGlue`

#### Scenario: Config applied before the logger is created

- **WHEN** a config sets the threshold of `mypkg` to `warn`, and
  `get_logger_glue("mypkg")` is called afterwards
- **THEN** it SHALL return a `LoggerGlue` with threshold `warn`

### Requirement: Default config is only loaded on request

`load_config()` without a config SHALL apply the default config, given by the
option `lgr.default_config` or else the environment variable
`LGR_DEFAULT_CONFIG`. If neither is set, it SHALL apply `basic_config()`. Unless
`load_config()` is called this way, lgr SHALL NOT read the default config.

#### Scenario: Default config is set

- **WHEN** `LGR_DEFAULT_CONFIG` is the path of a valid config and `load_config()`
  is called
- **THEN** the result SHALL be the same as with `load_config("<path>")`

#### Scenario: Default config uses an extension package

- **WHEN** the default config defines an appender with a class such as
  `lgrExtra::AppenderDynatrace`, and the first use of lgr in a session is
  `lgr::load_config()`
- **THEN** that appender SHALL be attached

#### Scenario: No default config is set

- **WHEN** `load_config()` is called and neither the option nor the environment
  variable is set
- **THEN** the root logger SHALL have a console appender, and other loggers SHALL
  be left as they are

#### Scenario: Default config cannot be applied

- **WHEN** the default config is invalid or the file does not exist, and
  `load_config()` is called
- **THEN** it SHALL fail with an error that names the file, and no logger SHALL be
  modified

#### Scenario: load_config() is not called

- **WHEN** `LGR_DEFAULT_CONFIG` is set, to a valid file or not, and lgr is loaded
- **THEN** the root logger SHALL have a console appender, and there SHALL be no
  warning about the default config

### Requirement: Default threshold of the root logger

The default threshold is the option `lgr.default_threshold`, or else the
environment variable `LGR_DEFAULT_THRESHOLD`, or else `info`. Without a config, it
SHALL be the threshold of the root logger unless one is given explicitly: when lgr
is loaded, in `basic_config()`, and in `lgr$config()` with `NULL` or a list of
settings. It SHALL NOT affect configs: if a config does not set the root
threshold, that SHALL be `info`.

#### Scenario: No config

- **WHEN** `LGR_DEFAULT_THRESHOLD` is `debug` and lgr is loaded
- **THEN** the root threshold SHALL be `debug`

#### Scenario: basic_config() without a threshold

- **WHEN** `LGR_DEFAULT_THRESHOLD` is `debug` and `basic_config()` is called, or
  `load_config()` without a default config
- **THEN** the root threshold SHALL be `debug`

#### Scenario: Threshold set by the script

- **WHEN** `LGR_DEFAULT_THRESHOLD` is `debug` and a script calls
  `basic_config(threshold = "warn")`
- **THEN** the root threshold SHALL be `warn`

#### Scenario: Config without a root threshold

- **WHEN** `LGR_DEFAULT_THRESHOLD` is `debug` and a config is applied that does not
  set the root threshold
- **THEN** the root threshold SHALL be `info`

#### Scenario: Config with a root threshold

- **WHEN** `LGR_DEFAULT_THRESHOLD` is `trace` and a config is applied that sets the
  root threshold to `warn`, whether it is the default config or not
- **THEN** the root threshold SHALL be `warn`

### Requirement: Values of the default threshold

The default threshold SHALL accept level names regardless of case, numbers, `off`
and `all`. An invalid value of the option or the environment variable SHALL give a
warning and SHALL be treated as not set. It SHALL NOT prevent lgr from being
loaded.

#### Scenario: Level name

- **WHEN** `LGR_DEFAULT_THRESHOLD` is `debug`, `DEBUG` or `500` and lgr is loaded
- **THEN** the root threshold SHALL be `500` and there SHALL be no warning

#### Scenario: Invalid environment variable

- **WHEN** `LGR_DEFAULT_THRESHOLD` is `loud` and lgr is loaded
- **THEN** there SHALL be a warning and the root threshold SHALL be `info`

#### Scenario: Invalid option

- **WHEN** the option `lgr.default_threshold` is `"loud"` and lgr is loaded
- **THEN** lgr SHALL load with a warning and the root threshold SHALL be `info`

### Requirement: Component toggle

Component definitions SHALL accept an optional boolean `enabled` key that
defaults to `true`. A component with `enabled: false` SHALL NOT be constructed,
and references to it SHALL be dropped without an error.

#### Scenario: Disabled named appender

- **WHEN** `appenders.metrics` has `enabled: false` and a logger lists
  `appenders: [console, metrics]`
- **THEN** the logger SHALL only have the `console` appender

#### Scenario: Disabled inline filter

- **WHEN** a logger lists one inline filter with `enabled: false` and one without
- **THEN** the logger SHALL only have the enabled filter

#### Scenario: Toggle via environment variable

- **WHEN** an appender sets `enabled: ${METRICS_ENABLED:-false}` and the variable
  is not set
- **THEN** the appender SHALL be treated as disabled

### Requirement: Function references in component arguments

Any constructor argument of a component definition SHALL accept the
`{ ref: <name> }` form, resolved with the same lookup rules as for filters and
`exception_handler`. In a config supplied as an R `list`, it SHALL also accept a
function. A plain `character` scalar SHALL be treated as a literal string.

#### Scenario: Layout argument resolved via ref

- **WHEN** a `layouts` component definition sets `transform_event: { ref: "myPkg::my_transform" }`
- **THEN** the resolved layout's `transform_event` argument SHALL be the
  function `myPkg::my_transform`

#### Scenario: Function in a list config

- **WHEN** an appender argument in a list config is a function
- **THEN** the constructor SHALL receive that function

#### Scenario: Bare string argument stays a literal

- **WHEN** an appender argument is a plain string that happens to match the
  name of a loaded function
- **THEN** the resolved appender SHALL receive the literal string, not the
  function

#### Scenario: Mapping with the key code is data

- **WHEN** a layout sets `transform_event_names: { code: eventCode }`
- **THEN** the layout SHALL rename the field `eventCode` to `code`

### Requirement: Buffered events of replaced appenders

Applying a config SHALL flush the buffered events of all appenders that were
attached to a logger before, including appenders nested in other appenders, before
`load_config()` returns. Appenders whose `flush_on_exit` is not `TRUE` SHALL NOT be
flushed.

#### Scenario: Buffer with a file

- **WHEN** an event is in the buffer of an `AppenderBuffer` that writes to a file,
  and a config without that appender is applied
- **THEN** the file SHALL contain the event when `load_config()` returns

#### Scenario: Nested buffers

- **WHEN** an event is in the buffer of an `AppenderBuffer` that writes to a second
  `AppenderBuffer`, which writes to a file, and another config is applied
- **THEN** the file SHALL contain the event when `load_config()` returns

#### Scenario: Flushing on exit is disabled

- **WHEN** the replaced appender has `flush_on_exit: false`
- **THEN** its buffered events SHALL NOT be written

#### Scenario: Config cannot be applied

- **WHEN** `load_config()` fails because the new config is invalid
- **THEN** the existing appenders SHALL keep their buffered events

### Requirement: Failed flush of a replaced appender

If a replaced appender cannot be flushed, `load_config()` SHALL give a warning that
contains the class of the appender and the reason. The new config SHALL still be
applied completely, and the other replaced appenders SHALL still be flushed. A
failed flush SHALL NOT be repeated for other loggers that share the appender.

#### Scenario: Destination is not available

- **WHEN** two buffering appenders are replaced, and flushing the first one throws
  an error
- **THEN** there SHALL be a warning, the events of the second one SHALL be written,
  and all loggers SHALL have the settings of the new config

#### Scenario: Shared appender

- **WHEN** two loggers share a replaced appender, and flushing it throws an error
- **THEN** there SHALL be exactly one attempt to flush it and one warning
