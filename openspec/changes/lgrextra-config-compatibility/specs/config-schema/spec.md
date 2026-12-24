# Spec Delta

## ADDED Requirements

### Requirement: Additional layout arguments of appenders

In an appender definition, every argument whose name ends in `_layout` SHALL
accept the same values as `layout`: the name of an entry of the top-level
`layouts` section, or an inline definition. This SHALL NOT apply to the arguments
of layouts and filters.

#### Scenario: Named layout

- **WHEN** `layouts` defines `subject` and an appender sets `subject_layout: subject`
- **THEN** the appender SHALL be constructed with that layout object

#### Scenario: Inline layout

- **WHEN** an appender sets `subject_layout: { class: LayoutFormat, fmt: "%m" }`
- **THEN** the appender SHALL be constructed with a `LayoutFormat` with that format

#### Scenario: Disabled layout

- **WHEN** an appender refers to a layout with `enabled: false` in `subject_layout`
- **THEN** the appender SHALL be constructed with its default for that argument

#### Scenario: Fields injected by a filter

- **WHEN** a filter is defined as `{ class: FilterInject, page_layout: wide }`
- **THEN** it SHALL inject the field `page_layout` with the value `wide`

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
