# config-schema

## Purpose

Defines the canonical configuration schema for lgr: the top-level document
structure, named reusable components (layouts, filters, appenders), the
logger hierarchy configuration, thresholds, coverage of lgr's constructs,
references to functions by name, and support for extension-package components.

## Requirements

### Requirement: Canonical top-level structure

The configuration format SHALL be a single canonical schema. A config document
SHALL be a mapping with an optional integer `version` field (defaulting to `1`
when omitted) and the following optional top-level sections: `layouts`,
`filters`, `appenders` and `loggers`.
The key `$schema` SHALL be accepted and SHALL have no effect.
Any other top-level key SHALL be rejected as invalid (see `config-validation`).

#### Scenario: Minimal config with only a root logger

- **WHEN** a config contains only `loggers: { root: { threshold: info } }`
- **THEN** it SHALL be accepted, `version` SHALL default to `1`, and the root
  logger's threshold SHALL be set to `info`

#### Scenario: Unknown top-level key is rejected

- **WHEN** a config contains a top-level key `appdenders`
- **THEN** loading SHALL fail with a validation error naming the offending key
  and SHALL NOT modify any logger

#### Scenario: Explicit unsupported version is rejected

- **WHEN** a config declares `version: 2`
- **THEN** loading SHALL fail with an error stating that only version `1` is
  supported

#### Scenario: Schema reference for editors

- **WHEN** an otherwise valid JSON config contains the top-level key `$schema` with the
  URL of the JSON Schema
- **THEN** it SHALL be accepted, both by lgr and by the shipped JSON Schema, and the
  result SHALL be the same as without the key

### Requirement: Named reusable components

The `layouts`, `filters`, and `appenders` sections SHALL each be a mapping from
a user-chosen component name to a component definition. A component definition
SHALL specify the R6 class to instantiate via a `class` key (e.g.
`class: AppenderConsole`) with the remaining keys supplied as constructor
arguments. Component names SHALL be usable as references elsewhere in the config.

#### Scenario: Named layout referenced by an appender

- **WHEN** `layouts` defines `text: { class: LayoutFormat, fmt: "%L %m" }` and
  an appender sets `layout: text`
- **THEN** the appender SHALL be constructed with the `LayoutFormat` instance
  defined under `text`

#### Scenario: Named appender referenced by multiple loggers

- **WHEN** two loggers both list the same named appender in their `appenders`
- **THEN** both loggers SHALL receive the same single constructed appender
  instance (definitions are resolved once and shared)

#### Scenario: Reference to an undefined component fails

- **WHEN** a logger references an appender name that is not defined in
  `appenders`
- **THEN** loading SHALL fail with an error naming the missing reference and its
  location

### Requirement: Logger hierarchy configuration

The `loggers` section SHALL be a mapping from logger name to logger
configuration. The key `root` SHALL configure the root logger. Slash-separated
names (e.g. `app/db`) SHALL configure descendant loggers. Each logger
configuration SHALL support `threshold`, `appenders`, `filters`, `propagate`,
and `exception_handler`. Appenders and filters on a logger SHALL be specifiable
either as references to named components or as inline definitions.

#### Scenario: Configuring a descendant logger

- **WHEN** `loggers` contains `app/db: { threshold: warn, propagate: false }`
- **THEN** the logger named `app/db` SHALL have threshold `warn` and propagate
  `false`

#### Scenario: Inline appender definition on a logger

- **WHEN** a logger's `appenders` contains an inline object with
  `class: AppenderConsole` rather than a name reference
- **THEN** that appender SHALL be constructed and attached to that logger

#### Scenario: Mixed references and inline definitions

- **WHEN** a logger's `appenders` list mixes a named reference and an inline
  definition
- **THEN** both SHALL be resolved and attached in the given order

### Requirement: Extension package components

A component's `class` SHALL support namespaced identifiers of the form
`pkg::ClassName` so that appenders, layouts, and filters provided by extension
packages (such as `lgrExtra`) can be configured.

#### Scenario: Namespaced appender class

- **WHEN** an appender is defined with `class: lgrExtra::AppenderSyslog` and the
  `lgrExtra` package is installed
- **THEN** the appender SHALL be constructed from that package's class

#### Scenario: Namespaced class from a missing package

- **WHEN** an appender references `pkg::AppenderX` and `pkg` is not installed
- **THEN** loading SHALL fail with an error naming the required package

### Requirement: Threshold off

Every `threshold` and `flush_threshold` in a config SHALL accept `off`. Because
YAML parsers read an unquoted `off` as a boolean, the value `false` SHALL be
treated as `off`.

#### Scenario: Silencing a logger

- **WHEN** a YAML config sets `noisy: { threshold: off }`, quoted or unquoted
- **THEN** events logged with the logger `noisy` SHALL NOT be processed by any
  appender

#### Scenario: Other booleans are rejected

- **WHEN** a logger or an appender in a config sets `threshold: on`
- **THEN** validation SHALL fail at the path of that threshold

#### Scenario: Buffer that no event flushes

- **WHEN** a YAML config sets `flush_threshold: off` for a buffering appender,
  quoted or unquoted
- **THEN** the appender SHALL be constructed, and an event of level `fatal` SHALL
  stay in its buffer while the buffer is not full

### Requirement: Coverage of lgr features

The schema SHALL be able to express every configurable lgr construct: all
appender classes and their constructor parameters (including console, file,
JSON, rotating-file, and buffer/memory appenders), all layout classes, both
R6 `EventFilter` objects and predicate-function filters, per-logger and
per-appender `threshold`, `propagate`, and `exception_handler`.

#### Scenario: Rotating file appender with parameters

- **WHEN** an appender is defined with `class: AppenderFileRotating` and
  rotation parameters (e.g. `size`, `max_backups`)
- **THEN** the appender SHALL be constructed with those parameters passed to its
  constructor

#### Scenario: Function-based filter

- **WHEN** an entry of a logger's `filters` is `{ ref: mypkg::my_predicate }`,
  naming a function of one argument `event`
- **THEN** that function SHALL be attached as a filter

#### Scenario: Glue layout

- **WHEN** a layout is defined with `class: LayoutGlue`
- **THEN** it SHALL be constructed like any other layout

### Requirement: Function values by reference

`exception_handler` and filter entries SHALL accept `{ ref: <name> }`, which
looks up the function `<name>` or `<pkg>::<name>`, and a function if the config is
an R `list`. A bare string SHALL name a function in `exception_handler`, and an
entry of the top-level `filters` section in filter entries. Filter entries SHALL
also accept `{ class: <FilterClass>, ... }`.

#### Scenario: Exception handler as a name reference

- **WHEN** a logger sets `exception_handler: lgr::default_exception_handler`
- **THEN** the named function SHALL be looked up and installed as that logger's
  exception handler

#### Scenario: Name reference to a missing function fails

- **WHEN** `exception_handler` names a function that cannot be resolved
- **THEN** loading SHALL fail with an error naming the unresolved reference and
  its path

#### Scenario: Filter as a name reference via ref

- **WHEN** a logger's filter entry is `{ ref: mypkg::my_predicate }`
- **THEN** the named function SHALL be resolved by lookup and attached as a
  filter, distinct from a bare-string entry (which is a named-component
  reference)

#### Scenario: Inline code is rejected

- **WHEN** an `exception_handler` or filter entry is `{ code: "<R source>" }`
- **THEN** validation SHALL fail with an error that refers to `ref`

### Requirement: Names without a package

A `class` or function name without `pkg::` SHALL only be looked up in lgr, base R and
the global environment, in this order. The result SHALL NOT depend on which other
packages are loaded or attached.

#### Scenario: Class of a loaded package

- **WHEN** a config uses `class: AppenderX`, which only exists in a package that is
  loaded or attached
- **THEN** validation SHALL fail, and the error SHALL refer to the form
  `pkg::ClassName`

#### Scenario: Function of an attached package

- **WHEN** a config uses `{ ref: my_filter }`, which only exists in an attached
  package
- **THEN** loading SHALL fail with an error that contains the name and its path

#### Scenario: Class and function defined in a script

- **WHEN** a script defines an appender class and a filter function in the global
  environment, and applies a config that uses both without `pkg::`
- **THEN** both SHALL be found

#### Scenario: Function of base R

- **WHEN** a config uses `timestamp_fmt: { ref: as.numeric }`
- **THEN** the function of base R SHALL be used

### Requirement: Thresholds in any case

Every `threshold` and `flush_threshold` in a config SHALL accept names of log levels,
`off` and `all` regardless of case. If a name matches a log level exactly, that
level SHALL be used.

#### Scenario: Uppercase level from the environment

- **WHEN** `LOG_LEVEL` is `DEBUG` and the root logger sets
  `threshold: ${LOG_LEVEL:-info}`
- **THEN** the threshold of the root logger SHALL be `debug`

#### Scenario: Uppercase flush threshold

- **WHEN** a buffering appender sets `flush_threshold: Error`
- **THEN** its flush threshold SHALL be `error`

#### Scenario: Unknown level

- **WHEN** a logger sets `threshold: LOUD`
- **THEN** validation SHALL fail at the path of that threshold and show `LOUD`

#### Scenario: Custom level with uppercase letters

- **WHEN** the custom log level `Audit` is registered and a logger sets
  `threshold: Audit`
- **THEN** the threshold SHALL be that level
