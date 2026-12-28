# Spec Delta

## ADDED Requirements

### Requirement: Threshold off

Every `threshold` in a config SHALL accept `off`. Because YAML parsers read an
unquoted `off` as a boolean, the value `false` SHALL be treated as `off`.

#### Scenario: Silencing a logger

- **WHEN** a YAML config sets `noisy: { threshold: off }`, quoted or unquoted
- **THEN** events logged with the logger `noisy` SHALL NOT be processed by any
  appender

#### Scenario: Other booleans are rejected

- **WHEN** a logger or an appender in a config sets `threshold: on`
- **THEN** validation SHALL fail at the path of that threshold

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

## MODIFIED Requirements

### Requirement: Canonical top-level structure

The configuration format SHALL be a single canonical schema. A config document
SHALL be a mapping with an optional integer `version` field (defaulting to `1`
when omitted) and the following optional top-level sections: `layouts`,
`filters`, `appenders` and `loggers`.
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

## REMOVED Requirements

### Requirement: Full feature coverage

**Reason**: Inline R code is no longer supported, and loggers have no `class`.
Replaced by "Coverage of lgr features".
**Migration**: See the replacement.

### Requirement: Function-valued keys

**Reason**: Inline R code is no longer supported.
Replaced by "Function values by reference".
**Migration**: See the replacement.
