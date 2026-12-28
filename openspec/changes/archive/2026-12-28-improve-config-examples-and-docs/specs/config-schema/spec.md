# Spec Delta

## MODIFIED Requirements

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
