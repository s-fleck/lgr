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
