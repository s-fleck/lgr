# Location of the shipped lgr configuration JSON Schema

lgr ships a [JSON Schema](https://json-schema.org/) describing its
declarative configuration format (see
[config](https://s-fleck.github.io/lgr/reference/config.md)) for use by
editors (e.g. the VS Code YAML/JSON Schema extensions) to provide
autocompletion and inline validation.

## Usage

``` r
config_schema_file()
```

## Value

a `character` scalar: the path to the installed JSON Schema file.

## Connecting an editor

The schema is also published at
`https://s-fleck.github.io/lgr/lgr-config-schema.json`. In YAML files,
refer to it in the first line. This is a comment that is read by the
YAML extension of VS Code, among others:

    # yaml-language-server: $schema=https://s-fleck.github.io/lgr/lgr-config-schema.json

In JSON files, use the top-level key `$schema`, which is ignored by lgr:

    {
      "$schema": "https://s-fleck.github.io/lgr/lgr-config-schema.json",
      "loggers": {
        "root": {
          "appenders": { "class": "AppenderConsole" }
        }
      }
    }

The published schema belongs to the newest version of lgr. The file that
`config_schema_file()` returns always matches the installed version, and
also works without internet access.

## Examples

``` r
config_schema_file()
#> [1] "/home/runner/work/_temp/Library/lgr/lgr-config-schema.json"

# `$schema` has no effect on the config
cfg <- '{
  "$schema": "https://s-fleck.github.io/lgr/lgr-config-schema.json",
  "loggers": {
    "root": {
      "appenders": { "class": "AppenderConsole" }
    }
  }
}'
if (requireNamespace("jsonlite")) {
  validate_config(cfg)
}
```
