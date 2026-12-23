## ADDED Requirements

### Requirement: Validation of generalized function-value positions

Validation SHALL apply the existing function-value rules (used for filters and
`exception_handler`) to `{ ref: ... }`/`{ code: ... }` values appearing in any
component constructor argument. An argument using `{ code: ... }` SHALL be
rejected unless the loader is called with `allow_code = TRUE`, reported with
the same path-addressed error format as other config errors. An argument using
`{ ref: ... }` whose `ref` value is not a `character` scalar SHALL be rejected.

#### Scenario: Non-scalar ref rejected

- **WHEN** a layout argument is `{ ref: ["a", "b"] }`
- **THEN** validation SHALL fail reporting that `ref` must be a character
  scalar, at the argument's path

#### Scenario: Code form in an argument gated by allow_code

- **WHEN** an appender argument uses `{ code: "function() 1" }` and validation
  runs without `allow_code`
- **THEN** validation SHALL fail with an error at that argument's path
  explaining that inline code is disabled by default

### Requirement: Validation of the enabled key

Validation SHALL reject a non-boolean value for `enabled` on any component
definition (`layouts`/`filters`/`appenders`) or logger definition, reporting
the path of the offending key. `enabled` SHALL be recognized as a valid key
alongside the existing keys for each definition kind (it SHALL NOT trigger an
"unknown key" error).

#### Scenario: Non-boolean enabled rejected

- **WHEN** an appender definition sets `enabled: "sure"`
- **THEN** validation SHALL fail reporting that a boolean was expected at that
  appender's `enabled` path

#### Scenario: enabled recognized as a valid logger key

- **WHEN** a logger definition sets `enabled: false` alongside `threshold`
- **THEN** validation SHALL succeed without an "unknown key" error for `enabled`

## MODIFIED Requirements

### Requirement: Shipped JSON Schema for editors

The package SHALL ship a machine-readable JSON Schema describing the config
format, installed under `inst/` so it is available in the installed package.
The schema SHALL be usable by external editors for autocompletion and inline
validation, and its constraints SHALL be consistent with the runtime
validator, including the generalized function-value form (`{ ref: ... }` /
`{ code: ... }`) accepted in any component constructor argument, and the
optional `enabled` boolean key on component and logger definitions.

#### Scenario: JSON Schema is installed and locatable

- **WHEN** the package is installed and the schema path is requested via
  `system.file()`
- **THEN** a non-empty JSON Schema file SHALL be returned

#### Scenario: Example configs validate against the schema

- **WHEN** the bundled example configs under `inst/configs/` are checked against
  the shipped JSON Schema
- **THEN** they SHALL validate successfully

#### Scenario: enabled and ref/code forms accepted in arbitrary arguments

- **WHEN** a component definition in an example config sets `enabled: false`
  or an arbitrary argument to `{ ref: "pkg::fun" }`
- **THEN** the shipped JSON Schema SHALL accept it without a schema violation
