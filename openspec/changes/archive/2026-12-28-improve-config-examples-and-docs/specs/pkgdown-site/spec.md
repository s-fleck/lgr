# Spec Delta

## ADDED Requirements

### Requirement: JSON Schema is published

The built site SHALL contain the JSON Schema for configs, identical to the file that is
installed with lgr, at the URL that the schema declares as its `$id`.

#### Scenario: Site is deployed

- **WHEN** the site has been deployed from `master`
- **THEN** `https://s-fleck.github.io/lgr/lgr-config-schema.json` SHALL return the
  schema

#### Scenario: Preview of a pull request

- **WHEN** the preview of a pull request has been deployed
- **THEN** its folder SHALL contain `lgr-config-schema.json`
