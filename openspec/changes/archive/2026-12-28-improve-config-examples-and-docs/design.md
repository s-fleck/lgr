# Design

## Context

See proposal.md for the motivation. `inst/configs/` contains `minimal.yaml`,
`recommended.yaml`, `production.yaml`, `production.json` and `advanced.yaml`. Tests
use the last three. The schema is in `inst/lgr-config-schema.json`, and its `$id` is
`https://s-fleck.github.io/lgr/lgr-config-schema.json`. The site is built into `docs/`
by `.github/workflows/pkgdown.yaml`.

## Goals / Non-Goals

**Non-Goals:**

- Resolving paths relative to the config file. A config can also be a string or a
  list, and other paths in R are relative to the working directory as well.
- Creating missing directories for log files. A mistyped path should be an error.
- Accepting other unknown top-level keys, such as `x-common` for YAML anchors.

## Decisions

### Three examples

`minimal.yaml` for a first try, `production.yaml` to copy into a project, and
`advanced.yaml` for toggles, functions and injected values. A JSON version adds nothing,
because the format is the same; the documentation of the schema shows a short JSON
config. The tests that read `production.json` get their own JSON fixture, so that
JSON files stay tested.

### Content of the production example

- a console and an `AppenderFile` with `LayoutJson`, both attached to the root logger
- `threshold: ${LOG_LEVEL:-info}` for the root logger, and `${LOG_FILE:-...}` with a
  file in the working directory as default, so that it works without a directory
- one logger of a package with a higher threshold, the most common reason to list a
  logger, without `propagate: false`
- comments on the working directory and on the reset of everything that is not listed

### Publishing the schema

One step in the workflow copies the file from `inst/` to `docs/` after the site is
built. The previews use the same step.

Alternative: `pkgdown/assets/`, which pkgdown copies by itself. That would need a second
copy of the schema in the repository, which can become outdated.

### Connecting editors

The documentation shows both ways with the published URL:

- YAML: `# yaml-language-server: $schema=<url>` as the first line, a comment that the
  YAML extension of VS Code reads
- JSON: the top-level key `$schema`

`config_schema_file()` stays, for work without internet access.

## Risks / Trade-offs

- [The published schema is that of `master` and can be newer than the installed lgr] →
  Mention it. `config_schema_file()` always matches the installed version.
- [The URL only works after #91 is merged] → Check it in the preview of the pull request
  first, and again after merging.
