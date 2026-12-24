# Design

## Context

See proposal.md for the motivation. The behaviour below was observed by running
lgrExtra 0.2.2 and its current `master` with `load_config()`, with mocked HTTP
requests and in-memory SQLite:

| Component | In a config today |
|---|---|
| `AppenderDynatrace`, incl. `LayoutJson` with `ref` and `httr2_req_callback` | works |
| `AppenderSendmail` without `subject_layout` | can be created |
| `AppenderDbi`, `AppenderPool`, `AppenderElasticSearch` | error, a connection object is required |
| `subject_layout` | error, a mapping or string is not a `Layout` |
| `serialized_cols: { fields: { class: ... } }` | no error, but stays a plain list |
| `col_types`, `syslog_levels` as mappings | error, a `character` vector is required |
| unquoted `flush_threshold: off` | error, also for `AppenderBuffer` of lgr |

`load_config()` constructs all components before it modifies any logger, and
`validate_config()` constructs none. `{ ref: ... }` works for every top-level
constructor argument and passes on the function itself.

lgrExtra is a separate repository. Its `AGENTS.md` requires a branch from
`origin/master`, one pull request, and approval by the owner before merging.

## Goals / Non-Goals

**Goals:**

- Every appender of lgrExtra can be used from a YAML file.
- Mistakes fail while the config is loaded, not when the first event is logged.

**Non-Goals:**

- Calling functions with arguments from a config, or connection arguments such as
  `host` for `AppenderElasticSearch`.
- `class: lgrExtra::DynatraceLayout` and `ElasticSearchLayout`. These are layout
  objects, not classes. They are the defaults of their appenders. To customise
  them, use `LayoutJson` with `transform_event: { ref:
  "lgrExtra::transform_event_dynatrace" }`, which already works.
- `serialized_cols` for `LayoutPostgres`, `LayoutMySql`, `LayoutRjdbc` and
  `LayoutRjdbcDb2`, which do not have this argument, and `max_nchar` of
  `SerializerJson`, which has no effect.
- Table names with a schema. A config cannot contain a `DBI::Id`; the connection
  function can set the default schema instead.

## Decisions

### Connections are given as functions

`conn` and `pool` accept a function without arguments. The constructor calls it
once, before anything else uses the connection, because the default `layout`
depends on it. The result is checked like a connection object today.

- Works with the existing `ref:` syntax, and is the same for all three appenders.
- Credentials and drivers stay in R code.
- A database that cannot be reached is an error of `load_config()`, and no logger
  is modified. `validate_config()` does not connect.
- This also applies to appenders that no logger uses, because `load_config()`
  constructs every named component. `enabled: false` prevents it. The help pages
  mention both.
- The setters `$set_conn()` and `$set_pool()` do not change.

Alternatives: *Arguments such as `host`* need no R code, but every appender would
need its own set. *A generic `call:` syntax in lgr* makes the format larger for
three appenders. Both were rejected by the user in favour of functions.

### A pool stays open by default, a connection does not

`close_on_exit` of `AppenderPool` stays `FALSE`, also if `pool` is a function. The
function may return a pool that the application shares, such as `myapp::get_pool`,
and closing it when a config is reloaded would break the application. For a pool
that only the appender uses, the config sets `close_on_exit: true`.

Alternative: `TRUE` as default for functions, with the documented requirement that
they return a new pool on each call. Rejected, because this is easy to miss and
the damage is larger than that of a pool that stays open.

`AppenderDbi` keeps `close_on_exit = TRUE`, also if `conn` is a function. A
connection usually belongs to one appender, and would otherwise stay open. The
function should return a new connection on each call. If it returns a shared one,
the config must set `close_on_exit: false`; the help page says so.

### A format string for `subject_layout`

`$set_subject_layout()` also accepts a `character` scalar `x`, which is short for
`LayoutFormat$new(fmt = x)`. The appenders for Pushbullet, Sendmail and Gmail all use
this setter, so lgr does not need to know the argument. Anything else that is not a
`Layout` is an error that names both accepted types.

A config cannot use another layout class, other settings of `LayoutFormat` or an entry
of the `layouts` section for the subject. This needs R code, which is acceptable for a
single line of text. The name of a layout would be used as the text of the subject, so
the help page says that the string is a format.

Alternatives:

- *lgr resolves every appender argument ending in `_layout` like `layout`.* Rejected by
  the user: a general rule with a hidden meaning of argument names, for a single
  argument.
- *lgr treats every mapping with a `class` key as a component.* Rejected, because
  `transform_event_names: { class: logger }` works today and would break.
- *Appender classes declare their layout arguments.* Only worth it if several
  appenders need it.

### One column name for `serialized_cols`

`serialized_cols: fields` is short for `list(fields = SerializerJson$new())`. This
covers the common case without nested components in lgr. The setter rejects lists
that are not named or have elements that are not a `Serializer`, so that the plain
list that is silently accepted today becomes an error. Other serializer settings
need R code.

Several names are an error. `SerializerJson` does not know the name of its column:
it writes all atomic custom fields of the event, so every column would get the
same content and lose its own value. A list value that has its own column is
already written as JSON without `serialized_cols`.

The JSON also contains `rawMsg`, as `SerializerJson` does today. The user decided to
keep this.

### Mappings for named character vectors

An internal helper in lgrExtra turns a named `list` into a named vector, for
`col_types` (`character`) and `syslog_levels` (`character` or numeric lgr levels, as
the argument already allows, e.g. `ERR: 200`). YAML does not allow duplicate
keys, but several lgr levels can map to the same syslog level, so a value may
have several elements: `DEBUG: [debug, trace]`.

### Tests

lgr tests use `AppenderBuffer`, so that they do not depend on lgrExtra. The tests
with appenders of lgrExtra are in lgrExtra.
They are skipped if the installed lgr does not export `load_config()`.

## Risks / Trade-offs

- [Existing serializers that do not inherit from `Serializer` are rejected] → The
  documentation already requires a `Serializer`; name the class in the error and
  mention the change in `NEWS.md` of lgrExtra.
- [If a constructor fails after connecting, its finalizer does not run] → The
  driver closes the connection on garbage collection. A pool returned by a function
  is closed explicitly if the constructor fails and `close_on_exit` is `TRUE`.
- [CloudWatch, Pushbullet, Gmail, syslog and Elasticsearch need services or
  packages that are not available locally] → Test that they can be constructed with
  mocks where possible, and report what could not be tested.
