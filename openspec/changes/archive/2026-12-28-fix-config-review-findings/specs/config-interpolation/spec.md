# Spec Delta

## MODIFIED Requirements

### Requirement: Type coercion of interpolated values

Interpolated values SHALL be leniently coerced so that a value produced by
interpolation behaves like the equivalent literal, because environment
variables are always strings but interpolation runs after parsing. When an
entire scalar value is produced by interpolation (`${VAR}` or `${VAR:-default}`
with no surrounding literal text), the resulting string SHALL be coerced as
follows: a number-like string SHALL become a number unless this changes it, a
boolean-like string (`true`/`false`, case-insensitive) SHALL become a logical,
and any other string SHALL remain a string. The target field and quotes in the
file SHALL NOT matter. When a `${VAR}` reference is only part
of a larger string (e.g. `${DIR}/app.log`), the result SHALL remain a string
with no numeric/boolean coercion. Coercion SHALL occur before validation so that
coerced values are validated and applied like literals.

#### Scenario: Number-like value coerced to a number

- **WHEN** `SIZE` is `1048576` and an appender sets `size: ${SIZE}`
- **THEN** the resolved value SHALL be the number `1048576`, identical to a
  literal `size: 1048576`

#### Scenario: Boolean-like value coerced to a logical

- **WHEN** `PROPAGATE` is `false` and a logger sets `propagate: ${PROPAGATE}`
- **THEN** the resolved value SHALL be the logical `FALSE`, identical to a
  literal `propagate: false`

#### Scenario: Non-numeric value remains a string

- **WHEN** `LOG_LEVEL` is `debug` and a value is exactly `${LOG_LEVEL}`
- **THEN** the resolved value SHALL be the string `debug`, treated identically
  to a literal `debug`

#### Scenario: Partial interpolation is not numerically coerced

- **WHEN** `PORT` is `8080` and a value is `host:${PORT}`
- **THEN** the resolved value SHALL be the string `host:8080` and SHALL NOT be
  coerced to a number

#### Scenario: Number that would be changed

- **WHEN** `ID` is `0012` or `2026.10` and a value is exactly `${ID}`
- **THEN** the resolved value SHALL be that string, unchanged

#### Scenario: Quoted reference is coerced

- **WHEN** `ID` is `12345` and a YAML config contains `id: "${ID}"`
- **THEN** the resolved value SHALL be the number `12345`
