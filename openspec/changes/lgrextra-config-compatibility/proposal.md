# Proposal

## Why

Config files are meant to describe the complete logging of a deployment, but
several components of lgrExtra cannot be used in them: the database and
Elasticsearch appenders need a live connection object, and some arguments are
rejected or silently ignored. This should be fixed before lgr 0.6.0 is released
with the new config system.

## What Changes

In lgr:

- Appender arguments whose name ends in `_layout`, such as `subject_layout` of
  the mail and Pushbullet appenders, accept a layout name or an inline
  definition, like `layout`.
- `flush_threshold` accepts an unquoted `off`, like `threshold`, and is checked
  by `validate_config()`.

In lgrExtra (separate branch from `master` and its own pull request):

- `conn` of `AppenderDbi` and `AppenderElasticSearch`, and `pool` of
  `AppenderPool`, also accept a function that returns the connection, e.g.
  `conn: { ref: "mypkg::connect_log_db" }`.
- `serialized_cols` of the DBI layouts also accepts column names, which are
  serialized as JSON. Anything that is not a serializer is an error; until now it
  was accepted and failed later.
- `col_types` of the DBI layouts and `syslog_levels` of `AppenderSyslog` accept a
  mapping (named `list`).
- Fix `AppenderPool` never returning one connection to the pool if `layout` is not
  set. With a pool of size 1, the appender cannot be created at all.
- Document how to use each appender in a config.

No breaking changes.

## Capabilities

### New Capabilities

None.

### Modified Capabilities

- `config-schema`: additional layout arguments of appenders, `off` for
  `flush_threshold`
- `config-validation`: checks for these arguments, also in the JSON Schema

lgrExtra has no OpenSpec specs. Its behaviour is described in design.md.

## Impact

- lgr: `R/config.R`, `inst/lgr-config-schema.json`, `?config`,
  `vignettes/lgr.Rmd`, `NEWS.md`, tests
- lgrExtra: `R/AppenderDbi.R`, `R/AppenderPool.R`, `R/AppenderElasticSearch.R`,
  `R/AppenderSyslog.R`, `R/LayoutDbi.R`, `man/`, `README.Rmd`, `NEWS.md`, tests
- Dependencies: none are added. lgrExtra keeps working with lgr 0.5.0, so the
  packages can be released in any order. Config files need lgr 0.6.0.
