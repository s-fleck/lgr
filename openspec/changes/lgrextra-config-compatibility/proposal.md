# Proposal

## Why

Config files are meant to describe the complete logging of a deployment, but
several components of lgrExtra cannot be used in them: the database and
Elasticsearch appenders need a live connection object, and some arguments are
rejected or silently ignored. This should be fixed before lgr 0.6.0 is released
with the new config system.

## What Changes

In lgr:

- `flush_threshold` accepts an unquoted `off`, like `threshold`, and is checked
  by `validate_config()`.
- The JSON Schema accepts an empty `layout`, like `validate_config()`.

In lgrExtra (separate branch from `master` and its own pull request):

- `conn` of `AppenderDbi` and `AppenderElasticSearch`, and `pool` of
  `AppenderPool`, also accept a function that returns the connection, e.g.
  `conn: { ref: "mypkg::connect_log_db" }`.
- `subject_layout` of the mail and Pushbullet appenders also accepts a format
  string, e.g. `subject_layout: "[myapp] %L: %m"`.
- `serialized_cols` of the DBI layouts also accepts the name of one column, which
  receives the custom fields and `rawMsg` of the event as JSON. Anything else that
  is not a named list of serializers is an error; until now it was accepted and
  failed later or wrote nothing.
- `col_types` of the DBI layouts and `syslog_levels` of `AppenderSyslog` accept a
  mapping (named `list`).
- Fix `AppenderPool` never returning one connection to the pool if `layout` is not
  set. With a pool of size 1, the appender cannot be created at all.
- Document how to use each appender in a config.

No breaking changes in lgr. In lgrExtra, custom serializers that do not inherit
from `Serializer` are now rejected. They worked until now, although the
documentation requires a `Serializer`.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `config-schema`: `off` for `flush_threshold`
- `config-validation`: checks for `flush_threshold`, also in the JSON Schema, and
  an empty `layout` in the JSON Schema

lgrExtra has no OpenSpec specs. Its behaviour is described in design.md.

## Impact

- lgr: `R/config.R`, `inst/lgr-config-schema.json`, `?config`, `NEWS.md`, tests
- lgrExtra: `R/AppenderDbi.R`, `R/AppenderPool.R`, `R/AppenderElasticSearch.R`,
  `R/AppenderSyslog.R`, `R/AppenderDigest.R`, `R/LayoutDbi.R`, `man/`, `README.Rmd`, `NEWS.md`, tests
- Dependencies: none are added. lgrExtra keeps working with lgr 0.5.0, so the
  packages can be released in any order. Config files need lgr 0.6.0.
