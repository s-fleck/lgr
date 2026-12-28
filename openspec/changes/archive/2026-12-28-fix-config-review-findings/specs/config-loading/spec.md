# Spec Delta

## ADDED Requirements

### Requirement: Buffered events of replaced appenders

Applying a config SHALL flush the buffered events of all appenders that were
attached to a logger before, including appenders nested in other appenders, before
`load_config()` returns. Appenders whose `flush_on_exit` is not `TRUE` SHALL NOT be
flushed.

#### Scenario: Buffer with a file

- **WHEN** an event is in the buffer of an `AppenderBuffer` that writes to a file,
  and a config without that appender is applied
- **THEN** the file SHALL contain the event when `load_config()` returns

#### Scenario: Nested buffers

- **WHEN** an event is in the buffer of an `AppenderBuffer` that writes to a second
  `AppenderBuffer`, which writes to a file, and another config is applied
- **THEN** the file SHALL contain the event when `load_config()` returns

#### Scenario: Flushing on exit is disabled

- **WHEN** the replaced appender has `flush_on_exit: false`
- **THEN** its buffered events SHALL NOT be written

#### Scenario: Config cannot be applied

- **WHEN** `load_config()` fails because the new config is invalid
- **THEN** the existing appenders SHALL keep their buffered events

### Requirement: Failed flush of a replaced appender

If a replaced appender cannot be flushed, `load_config()` SHALL give a warning that
contains the class of the appender and the reason. The new config SHALL still be
applied completely, and the other replaced appenders SHALL still be flushed. A
failed flush SHALL NOT be repeated for other loggers that share the appender.

#### Scenario: Destination is not available

- **WHEN** two buffering appenders are replaced, and flushing the first one throws
  an error
- **THEN** there SHALL be a warning, the events of the second one SHALL be written,
  and all loggers SHALL have the settings of the new config

#### Scenario: Shared appender

- **WHEN** two loggers share a replaced appender, and flushing it throws an error
- **THEN** there SHALL be exactly one attempt to flush it and one warning
