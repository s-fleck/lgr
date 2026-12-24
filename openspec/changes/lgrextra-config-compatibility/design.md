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
- `serialized_cols` for `LayoutPostgres`, `LayoutMySql` and `LayoutRjdbc`, which do
  not have this argument, and `max_nchar` of `SerializerJson`, which has no effect.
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
- The setters `$set_conn()` and `$set_pool()` do not change.

Alternatives: *Arguments such as `host`* need no R code, but every appender would
need its own set. *A generic `call:` syntax in lgr* makes the format larger for
three appenders. Both were rejected by the user in favour of functions.

### The appender closes a pool that it created

`close_on_exit` of `AppenderPool` is `FALSE` by default, because a pool usually
belongs to the caller. If `pool` is a function, nobody else has a reference to the
pool, so the default becomes `TRUE` in that case. `AppenderDbi` already closes its
connection by default.

### `_layout` arguments instead of a general rule for components

lgr resolves appender arguments ending in `_layout` like `layout`. This supports
names as well as inline definitions, with the existing functions for `layout`.

Alternative: treat every mapping with a `class` key as a component. Rejected,
because `transform_event_names: { class: logger }` works today and would break, and
a bare name in `subject_layout` would still not be a reference. For the same reason
the rule is limited to appenders: `FilterInject` accepts arbitrary field names.
`instantiate_component()` therefore needs to know the type of the component, as
`validate_component_def()` already does.

### Column names for `serialized_cols`

`serialized_cols: [fields]` is short for `list(fields = SerializerJson$new())`. This
covers the common case without nested components in lgr. The setter rejects lists
with elements that are not a `Serializer`, so that the plain list that is
silently accepted today becomes an error. Other serializer settings need R code.

### Mappings for named character vectors

An internal helper in lgrExtra turns a named `list` of `character` values into a named
`character` vector, for `col_types` and `syslog_levels`. YAML does not allow duplicate
keys, but several lgr levels can map to the same syslog level, so a value may
have several elements: `DEBUG: [debug, trace]`.

### Tests

lgr tests use small R6 classes defined in the test, so that they do not depend on
the installed version of lgrExtra. The tests with real appenders are in lgrExtra.
They are skipped if the installed lgr does not export `load_config()`.

## Risks / Trade-offs

- [Existing serializers that do not inherit from `Serializer` are rejected] → The
  documentation already requires a `Serializer`; name the class in the error.
- [An appender of another package has a `*_layout` argument that is not a layout] →
  None is known in lgr or lgrExtra; document the rule in `?config`.
- [If a constructor fails after connecting, its finalizer does not run] → The
  driver closes the connection on garbage collection. A pool is closed explicitly
  if the constructor fails and the pool was created by the function.
- [CloudWatch, Pushbullet, Gmail, syslog and Elasticsearch need services or
  packages that are not available locally] → Test that they can be constructed with
  mocks where possible, and report what could not be tested.
