# Spec Delta

## ADDED Requirements

### Requirement: Validation of additional layout arguments

Validation SHALL check appender arguments whose name ends in `_layout` by the same
rules as `layout`, and report errors at the path of the argument.

#### Scenario: Unknown layout name

- **WHEN** the appender `mail` sets `subject_layout: subjct` and `layouts` defines
  `subject`
- **THEN** validation SHALL fail at `appenders.mail.subject_layout` and suggest
  `subject`

### Requirement: Validation of flush thresholds

Validation SHALL reject a `flush_threshold` of an appender that is not a valid
threshold. An empty `flush_threshold` SHALL be accepted.

#### Scenario: Invalid flush threshold

- **WHEN** the appender `buffer` sets `flush_threshold: eror`
- **THEN** validation SHALL fail at `appenders.buffer.flush_threshold`

### Requirement: JSON Schema covers all layout and threshold arguments

The shipped JSON Schema SHALL describe `flush_threshold` and the arguments ending
in `_layout` of appenders, consistent with the runtime validator.

#### Scenario: Valid appender definition

- **WHEN** an appender sets `flush_threshold: false` and an inline `subject_layout`
- **THEN** the JSON Schema SHALL accept it

#### Scenario: Wrong type

- **WHEN** an appender sets `subject_layout: 1`
- **THEN** the JSON Schema SHALL report a violation
