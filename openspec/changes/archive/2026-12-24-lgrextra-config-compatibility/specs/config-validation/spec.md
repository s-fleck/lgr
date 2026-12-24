# Spec Delta

## ADDED Requirements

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
