# config-examples Specification

## Purpose

Defines the example configs that are installed with lgr, so that users can copy a
config that works and is safe to use in a real project.

## Requirements

### Requirement: Installed example configs

lgr SHALL install the example configs `minimal.yaml`, `production.yaml` and
`advanced.yaml`. Each SHALL be valid and SHALL start with a comment that says what it
is for.

#### Scenario: Examples are valid

- **WHEN** `validate_config()` is called for each installed example
- **THEN** it SHALL succeed without a warning

### Requirement: Production example

`production.yaml` SHALL log to the console and to a JSON file, and SHALL work without
changes and without any environment variables. The log level and the path of the file
SHALL be configurable with environment variables. Events SHALL keep their level.

#### Scenario: Used without changes

- **WHEN** `production.yaml` is applied in an empty, writable working directory and an
  event is logged
- **THEN** the event SHALL be written to the console and to the file

#### Scenario: Errors stay errors

- **WHEN** `production.yaml` is applied and an error is logged with any logger that the
  example lists, or with one that it does not list
- **THEN** the JSON file SHALL contain that event with the level `error`

#### Scenario: Level from the environment

- **WHEN** `LOG_LEVEL` is `debug` and `production.yaml` is applied
- **THEN** a `debug` event SHALL be written to the JSON file

### Requirement: Examples are documented

`?config` and the vignette SHALL name the example configs and show how to find them in
the installed package.

#### Scenario: Finding an example

- **WHEN** a user runs the documented code
- **THEN** it SHALL return the path of an existing example config
