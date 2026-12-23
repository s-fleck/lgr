# Spec Delta

## ADDED Requirements

### Requirement: Disabled components are not interpolated

The `enabled` key of a component definition SHALL be interpolated first. If the
component is disabled, the rest of its definition SHALL NOT be interpolated, so
that it may refer to environment variables that are not set.

#### Scenario: Secret of a disabled appender is not set

- **WHEN** an appender sets `enabled: ${DT_ENABLED:-false}` and `url: ${DT_URL}`,
  and neither variable is set
- **THEN** loading SHALL succeed without that appender

#### Scenario: Secret of an enabled appender is not set

- **WHEN** the same config is loaded with `DT_ENABLED` set to `true`
- **THEN** loading SHALL fail with an error naming `DT_URL`

## REMOVED Requirements

### Requirement: Inline code payloads are not interpolated

**Reason**: Configs no longer support inline code.
**Migration**: None needed. The key `code` has no special meaning anymore.
