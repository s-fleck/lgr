# Proposal

## Why

The new config system works, but it is hard to get started with. The example configs
are not mentioned anywhere in the documentation, and the production example hides
errors. The JSON Schema for editors cannot be connected in the usual way. This should
be fixed before lgr 0.6.0 is released.

## What Changes

- Rewrite `production.yaml` as a commented starting point for real projects. It
  currently uses `FilterForceLevel`, so that errors of one logger are logged with the
  level `info`.
- Remove `recommended.yaml`, which only shows how to keep events in memory, and
  `production.json`, which duplicates `production.yaml`.
- Mention the example configs in `?config` and in the vignette.
- Accept and ignore the top-level key `$schema`, which editors use to find the JSON
  Schema of a file. Until now it was an unknown key.
- Publish the JSON Schema on the pkgdown site, at the URL that it already declares as
  its `$id` and that currently does not exist. Show how to connect it in editors.
- Document that relative paths in a config refer to the working directory at the time of
  writing, not to the directory of the config file.
- Remove the draft vignette `lgr-configs.Rmd`, which only prints two of the examples.

## Capabilities

### New Capabilities

- `config-examples`: the example configs that are installed with lgr

### Modified Capabilities

- `config-schema`: the top-level key `$schema`
- `pkgdown-site`: the JSON Schema is part of the site

## Impact

- `inst/configs/`, `inst/draft_vignettes/lgr-configs.Rmd`,
  `inst/lgr-config-schema.json`, `R/config.R`
- `?config`, `?config_schema_file`, `vignettes/lgr.Rmd`, `NEWS.md`
- `.github/workflows/pkgdown.yaml`
- Tests that use `production.json`
- `recommended.yaml` is part of released versions of lgr, but was never documented.
  Its removal is mentioned in `NEWS.md`
- Implemented after `fix-config-review-findings`, because both change `R/config.R` and
  the examples should pass the stricter validation. Both are part of pull request #91
  (branch `0.6.0`).
