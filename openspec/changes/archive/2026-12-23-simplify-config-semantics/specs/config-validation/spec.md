# Spec Delta

## ADDED Requirements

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

## MODIFIED Requirements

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

## REMOVED Requirements

### Requirement: Validation of generalized function-value positions

**Reason**: Inline R code is no longer supported.
Replaced by "Validation of function references".
**Migration**: See the replacement.

### Requirement: Validation of the enabled key

**Reason**: Logger definitions have no `enabled` key anymore.
Replaced by "Validation of the component toggle".
**Migration**: See the replacement.

### Requirement: Shipped JSON Schema for editors

**Reason**: Inline R code is no longer supported, and loggers have no `enabled` key.
Replaced by "JSON Schema for editors".
**Migration**: See the replacement.
