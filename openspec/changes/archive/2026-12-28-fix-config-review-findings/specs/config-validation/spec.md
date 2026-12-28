# Spec Delta

## ADDED Requirements

### Requirement: Validation of component classes

Validation SHALL reject a component whose `class` does not exist, at the path of
that `class`. Disabled components SHALL NOT be checked. Validation SHALL NOT
construct any component.

#### Scenario: Misspelled class

- **WHEN** the appender `con` has `class: AppenderConsle`
- **THEN** validation SHALL fail at `appenders.con.class`

#### Scenario: Class missing from an installed package

- **WHEN** an appender has `class: pkg::AppenderNope`, and `pkg` is installed but
  does not contain that class
- **THEN** validation SHALL fail at the path of that `class`

#### Scenario: Validation has no side effects on files

- **WHEN** `validate_config()` is called for a config with an `AppenderFile` whose
  file does not exist
- **THEN** it SHALL succeed and the file SHALL NOT be created

### Requirement: Classes from unavailable packages

If a component uses a class from a package that cannot be loaded,
`validate_config()` SHALL give a warning that contains the name of the package, and
SHALL still check the rest of the config. `load_config()` SHALL fail.

#### Scenario: CI pipeline without the package

- **WHEN** `validate_config()` is called for an otherwise valid config that uses
  `pkg::AppenderX`, and `pkg` is not installed
- **THEN** it SHALL return `TRUE` with a warning that names `pkg`

#### Scenario: Unavailable package of a disabled component

- **WHEN** the only component that uses `pkg` has `enabled: false`
- **THEN** there SHALL be no warning and no error

### Requirement: Validation of constructor arguments

Validation SHALL reject keys of a component definition that are not arguments of
the constructor of its class, unless the constructor accepts arbitrary arguments.
The error SHALL contain the path of the key and a did-you-mean suggestion for likely
typos, but SHALL NOT contain the value.

#### Scenario: Misspelled argument

- **WHEN** the appender `con` of class `AppenderConsole` sets `treshold: info`
- **THEN** validation SHALL fail at `appenders.con.treshold` and suggest `threshold`

#### Scenario: Secret in a misspelled argument

- **WHEN** a component sets the unknown argument `tokn: ${TOKEN}`
- **THEN** the error SHALL NOT contain the value of `TOKEN`

#### Scenario: Inherited constructor

- **WHEN** a class has no constructor of its own, and a config uses the arguments of
  the constructor that it inherits
- **THEN** validation SHALL succeed

#### Scenario: Arbitrary arguments

- **WHEN** a filter of class `FilterInject` sets `app: myapp`
- **THEN** validation SHALL succeed

### Requirement: Constructor errors name the component

If a component cannot be constructed, the error SHALL contain the path of the
component and the message of the constructor.

#### Scenario: Invalid argument of a named appender

- **WHEN** the directory for the file of the appender `logfile` does not exist
- **THEN** the error of `load_config()` SHALL contain `appenders.logfile` and the
  original message

#### Scenario: Inline appender in a list

- **WHEN** the second appender in the list of the logger `app` is an inline
  definition that cannot be constructed
- **THEN** the error SHALL contain `loggers.app.appenders[1]`

#### Scenario: Wrong kind of component

- **WHEN** an entry of the `appenders` of the root logger is defined with
  `class: LayoutFormat`
- **THEN** the error SHALL contain the path of that entry

#### Scenario: Wrong kind of filter

- **WHEN** an entry of the `filters` of the root logger is defined with
  `class: LayoutFormat`
- **THEN** the error SHALL contain the path of that entry

### Requirement: Misspelled root logger

Validation SHALL reject a logger whose name differs from `root` only in case, and
SHALL suggest `root`.

#### Scenario: Capitalised root

- **WHEN** a config contains `loggers: { Root: { threshold: warn } }`
- **THEN** validation SHALL fail at `loggers.Root` and suggest `root`

### Requirement: Empty configs

A config file or string without content SHALL be rejected with an error that says that
the config is empty.

#### Scenario: File that contains only comments

- **WHEN** `load_config("lgr.yaml")` is called and the file contains only comments
- **THEN** the error SHALL contain `lgr.yaml` and say that the config is empty, and no
  logger SHALL be modified
