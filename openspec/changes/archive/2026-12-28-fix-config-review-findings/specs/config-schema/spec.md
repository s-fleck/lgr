# Spec Delta

## ADDED Requirements

### Requirement: Names without a package

A `class` or function name without `pkg::` SHALL only be looked up in lgr, base R and
the global environment, in this order. The result SHALL NOT depend on which other
packages are loaded or attached.

#### Scenario: Class of a loaded package

- **WHEN** a config uses `class: AppenderX`, which only exists in a package that is
  loaded or attached
- **THEN** validation SHALL fail, and the error SHALL refer to the form
  `pkg::ClassName`

#### Scenario: Function of an attached package

- **WHEN** a config uses `{ ref: my_filter }`, which only exists in an attached
  package
- **THEN** loading SHALL fail with an error that contains the name and its path

#### Scenario: Class and function defined in a script

- **WHEN** a script defines an appender class and a filter function in the global
  environment, and applies a config that uses both without `pkg::`
- **THEN** both SHALL be found

#### Scenario: Function of base R

- **WHEN** a config uses `timestamp_fmt: { ref: as.numeric }`
- **THEN** the function of base R SHALL be used

### Requirement: Thresholds in any case

Every `threshold` and `flush_threshold` in a config SHALL accept names of log levels,
`off` and `all` regardless of case. If a name matches a log level exactly, that
level SHALL be used.

#### Scenario: Uppercase level from the environment

- **WHEN** `LOG_LEVEL` is `DEBUG` and the root logger sets
  `threshold: ${LOG_LEVEL:-info}`
- **THEN** the threshold of the root logger SHALL be `debug`

#### Scenario: Uppercase flush threshold

- **WHEN** a buffering appender sets `flush_threshold: Error`
- **THEN** its flush threshold SHALL be `error`

#### Scenario: Unknown level

- **WHEN** a logger sets `threshold: LOUD`
- **THEN** validation SHALL fail at the path of that threshold and show `LOUD`

#### Scenario: Custom level with uppercase letters

- **WHEN** the custom log level `Audit` is registered and a logger sets
  `threshold: Audit`
- **THEN** the threshold SHALL be that level
