# config-validation

## Purpose

Defines validation of lgr configs prior to application: strict schema
validation, precise path-addressed error messages with did-you-mean
suggestions, reference-integrity and cycle detection among named components,
and the shipped JSON Schema for external editor support.

## Requirements

### Requirement: Strict pre-application validation

Every config SHALL be validated against the canonical schema before it is
applied. Validation SHALL reject unknown keys, wrong value types, unsupported
`version` values, malformed component definitions, and references to undefined
components. A config that fails validation SHALL NOT modify the logger
hierarchy.

#### Scenario: Unknown key rejected

- **WHEN** a logger definition contains the key `propogate`
- **THEN** validation SHALL fail and report the unknown key

#### Scenario: Wrong value type rejected

- **WHEN** `propagate` is set to the string `"maybe"`
- **THEN** validation SHALL fail reporting that a boolean was expected

#### Scenario: Valid config passes

- **WHEN** a fully well-formed config is validated
- **THEN** validation SHALL succeed and the config SHALL be applied

### Requirement: Precise, path-addressed error messages

Validation errors SHALL identify the exact location of the problem using a
dotted/indexed path (e.g. `loggers.app.appenders[2]`) and SHALL describe what
was expected. When an error is likely a typo of a known key or a known
component name, the message SHALL include a did-you-mean suggestion.

#### Scenario: Path is reported for a nested error

- **WHEN** the third appender reference of logger `app` is undefined
- **THEN** the error message SHALL include the path `loggers.app.appenders[2]`
  and the offending reference value

#### Scenario: Did-you-mean suggestion for a typo

- **WHEN** a logger references appender `consle` while `console` is defined
- **THEN** the error SHALL suggest `console`

#### Scenario: Multiple errors surfaced together

- **WHEN** a config has more than one validation error
- **THEN** validation SHOULD report all detected errors rather than only the
  first

### Requirement: Reference integrity and cycle detection

Validation SHALL verify that every component reference resolves to a defined
component and SHALL detect cyclic references among named components, failing
with an error that names the cycle.

#### Scenario: Cyclic component references detected

- **WHEN** named components reference each other in a cycle
- **THEN** validation SHALL fail with an error naming the components in the cycle

#### Scenario: Dangling reference detected

- **WHEN** an appender references a layout name that is not defined
- **THEN** validation SHALL fail naming the missing layout and the referring
  appender

### Requirement: Errors name the config file

When a config is read from a file, errors about parsing, interpolating,
validating or resolving it SHALL include the path of the file.

#### Scenario: Validation error in a file

- **WHEN** `load_config("lgr.yaml")` is called and the file has an unknown key
- **THEN** the error SHALL contain `lgr.yaml` and the path of the unknown key

### Requirement: Removed keys are rejected

Validation SHALL reject `disable_existing_loggers` at the top level, and `class`
and `enabled` in logger definitions, like any other unknown key.

#### Scenario: Logger with enabled

- **WHEN** a logger definition contains `enabled: false`
- **THEN** validation SHALL fail, naming the key and its path

### Requirement: Validation of function references

Validation SHALL apply the function-value rules used for filters and
`exception_handler` to `{ ref: ... }` values in any component constructor
argument. A `ref` that is not a `character` scalar SHALL be rejected.

#### Scenario: Non-scalar ref rejected

- **WHEN** a layout argument is `{ ref: ["a", "b"] }`
- **THEN** validation SHALL fail reporting that `ref` must be a character
  scalar, at the argument's path

### Requirement: Validation of the component toggle

Validation SHALL reject a non-boolean value for `enabled` on any component
definition (`layouts`/`filters`/`appenders`), reporting the path of the
offending key.

#### Scenario: Non-boolean enabled rejected

- **WHEN** an appender definition sets `enabled: "sure"`
- **THEN** validation SHALL fail reporting that a boolean was expected at that
  appender's `enabled` path

### Requirement: JSON Schema for editors

The package SHALL ship a machine-readable JSON Schema describing the config
format, installed under `inst/` so it is available in the installed package.
The schema SHALL be usable by external editors for autocompletion and inline
validation, and its constraints SHALL be consistent with the runtime
validator, including the `{ ref: ... }` form accepted in any component
constructor argument, the optional `enabled` key on component definitions, and
`${VAR}` references in boolean positions.

#### Scenario: JSON Schema is installed and locatable

- **WHEN** the package is installed and the schema path is requested via
  `system.file()`
- **THEN** a non-empty JSON Schema file SHALL be returned

#### Scenario: Example configs validate against the schema

- **WHEN** the bundled example configs under `inst/configs/` are checked against
  the shipped JSON Schema
- **THEN** they SHALL validate successfully

#### Scenario: enabled and ref forms accepted in arbitrary arguments

- **WHEN** a component definition in an example config sets `enabled: false`
  or an arbitrary argument to `{ ref: "pkg::fun" }`
- **THEN** the shipped JSON Schema SHALL accept it without a schema violation

#### Scenario: Unquoted off is accepted

- **WHEN** a YAML config sets the threshold of a logger to unquoted `off`, which
  editors read as `false`
- **THEN** the shipped JSON Schema SHALL accept it without a schema violation

### Requirement: Validation of flush thresholds

Validation SHALL reject a `flush_threshold` of an appender that is not a valid
threshold. An empty `flush_threshold` SHALL be accepted.

#### Scenario: Invalid flush threshold

- **WHEN** the appender `buffer` sets `flush_threshold: eror`
- **THEN** validation SHALL fail at `appenders.buffer.flush_threshold`

### Requirement: JSON Schema covers flush thresholds and empty layouts

The shipped JSON Schema SHALL describe the `flush_threshold` of appenders and accept
an empty `layout`, consistent with the runtime validator.

#### Scenario: Valid flush thresholds

- **WHEN** an appender sets `flush_threshold` to `false`, to `error` or to no value
- **THEN** the JSON Schema SHALL accept it

#### Scenario: Wrong type

- **WHEN** an appender sets `flush_threshold: true`
- **THEN** the JSON Schema SHALL report a violation

#### Scenario: Empty layout

- **WHEN** an appender contains the key `layout` without a value
- **THEN** the JSON Schema SHALL accept it

### Requirement: Validation of component classes

Validation SHALL reject a component whose `class` does not exist, at the path of
that `class`. Disabled components SHALL NOT be checked. Validation SHALL NOT
construct any component.

#### Scenario: Misspelled class

- **WHEN** the appender `con` has `class: AppenderConsle`
- **THEN** validation SHALL fail at `appenders.con.class`

#### Scenario: Class missing from an installed package

- **WHEN** an appender has `class: pkg::AppenderNope`, and `pkg` is installed but
  does not contain that class
- **THEN** validation SHALL fail at the path of that `class`

#### Scenario: Validation has no side effects on files

- **WHEN** `validate_config()` is called for a config with an `AppenderFile` whose
  file does not exist
- **THEN** it SHALL succeed and the file SHALL NOT be created

### Requirement: Classes from unavailable packages

If a component uses a class from a package that cannot be loaded,
`validate_config()` SHALL give a warning that contains the name of the package, and
SHALL still check the rest of the config. `load_config()` SHALL fail.

#### Scenario: CI pipeline without the package

- **WHEN** `validate_config()` is called for an otherwise valid config that uses
  `pkg::AppenderX`, and `pkg` is not installed
- **THEN** it SHALL return `TRUE` with a warning that names `pkg`

#### Scenario: Unavailable package of a disabled component

- **WHEN** the only component that uses `pkg` has `enabled: false`
- **THEN** there SHALL be no warning and no error

### Requirement: Validation of constructor arguments

Validation SHALL reject keys of a component definition that are not arguments of
the constructor of its class, unless the constructor accepts arbitrary arguments.
The error SHALL contain the path of the key and a did-you-mean suggestion for likely
typos, but SHALL NOT contain the value.

#### Scenario: Misspelled argument

- **WHEN** the appender `con` of class `AppenderConsole` sets `treshold: info`
- **THEN** validation SHALL fail at `appenders.con.treshold` and suggest `threshold`

#### Scenario: Secret in a misspelled argument

- **WHEN** a component sets the unknown argument `tokn: ${TOKEN}`
- **THEN** the error SHALL NOT contain the value of `TOKEN`

#### Scenario: Inherited constructor

- **WHEN** a class has no constructor of its own, and a config uses the arguments of
  the constructor that it inherits
- **THEN** validation SHALL succeed

#### Scenario: Arbitrary arguments

- **WHEN** a filter of class `FilterInject` sets `app: myapp`
- **THEN** validation SHALL succeed

### Requirement: Constructor errors name the component

If a component cannot be constructed, the error SHALL contain the path of the
component and the message of the constructor.

#### Scenario: Invalid argument of a named appender

- **WHEN** the directory for the file of the appender `logfile` does not exist
- **THEN** the error of `load_config()` SHALL contain `appenders.logfile` and the
  original message

#### Scenario: Inline appender in a list

- **WHEN** the second appender in the list of the logger `app` is an inline
  definition that cannot be constructed
- **THEN** the error SHALL contain `loggers.app.appenders[1]`

#### Scenario: Wrong kind of component

- **WHEN** an entry of the `appenders` of the root logger is defined with
  `class: LayoutFormat`
- **THEN** the error SHALL contain the path of that entry

#### Scenario: Wrong kind of filter

- **WHEN** an entry of the `filters` of the root logger is defined with
  `class: LayoutFormat`
- **THEN** the error SHALL contain the path of that entry

### Requirement: Misspelled root logger

Validation SHALL reject a logger whose name differs from `root` only in case, and
SHALL suggest `root`.

#### Scenario: Capitalised root

- **WHEN** a config contains `loggers: { Root: { threshold: warn } }`
- **THEN** validation SHALL fail at `loggers.Root` and suggest `root`

### Requirement: Empty configs

A config file or string without content SHALL be rejected with an error that says that
the config is empty.

#### Scenario: File that contains only comments

- **WHEN** `load_config("lgr.yaml")` is called and the file contains only comments
- **THEN** the error SHALL contain `lgr.yaml` and say that the config is empty, and no
  logger SHALL be modified
