# Spec Delta

## MODIFIED Requirements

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
