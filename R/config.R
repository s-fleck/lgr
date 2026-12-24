#' Declarative Logger Configuration
#'
#' @description
#' lgr can be configured from a single YAML or JSON file (or an equivalent \R
#' `list`) that describes the *entire* logger hierarchy: the root logger,
#' descendant loggers, and reusable named `layouts`, `filters` and `appenders`.
#' Use [load_config()] to apply a config, and [validate_config()] to check one
#' without applying it.
#'
#' @section One config per deployment:
#' lgr expects one complete config that describes the logging of a whole project
#' or deployment. **What is not in the config does not exist:** the result of
#' applying it does not depend on anything that was configured before.
#'
#' * Loggers that are not listed, including the root logger, are reset: they have
#'   no appenders, no filters, no threshold of their own, and they propagate. The
#'   threshold of the root logger is reset to `info`.
#' * Settings that a listed logger does not specify are reset to the same defaults.
#' * No appenders are added that the config does not contain. If no logger has an
#'   `appenders` key, nothing would be logged, so lgr warns. Use `appenders: []`
#'   if that is intended.
#'
#' Existing logger objects are only reconfigured, never replaced, so references
#' to them (such as the `lg` object of a package) stay valid.
#'
#' Applying a second config replaces the first one. To combine several configs,
#' for example a default and one per environment, merge them as \R lists (e.g.
#' with [utils::modifyList()] or the \pkg{config} package) and pass the result to
#' [load_config()]. If only a few values differ, environment variables are usually
#' enough (see below).
#'
#' @section Applying a config:
#' Scripts call `lgr::load_config()` **once at the start**, either with a config
#' or without arguments to use the default config. The default config is given by
#' the option `lgr.default_config` or else the environment variable
#' `LGR_DEFAULT_CONFIG`. These have no effect unless `load_config()` is called
#' without arguments; just loading lgr does not read them.
#'
#' Packages should never call `load_config()`, especially not in `.onLoad()`:
#' logging is configured by the user of a package, and packages that depend on
#' lgr may not be loadable at that point.
#'
#' The default threshold (option `lgr.default_threshold` or environment variable
#' `LGR_DEFAULT_THRESHOLD`) is meant for scripts that use lgr without a config. It
#' has no effect on configs. To change the level of a config from outside, use
#' `threshold: ${LOG_LEVEL:-info}`.
#'
#' @section Top-level structure:
#' A config is a mapping with the following keys, all of which are optional:
#'
#' * `version`: must be `1`, which is also the default.
#' * `layouts`, `filters`, `appenders`: mappings from a name of your choice to a
#'   component definition.
#' * `loggers`: a mapping from logger name to logger definition. `root` is the root
#'   logger, names separated by `/`, such as `app/db`, are its descendants.
#'
#' @section Loggers:
#' A logger definition supports `threshold`, `appenders`, `filters`, `propagate`
#' and `exception_handler`. `appenders` and `filters` accept a name, a component
#' definition, or a list or mapping of these.
#'
#' Use `threshold: off` to silence a logger. YAML reads an unquoted `off` as
#' `false`, so lgr treats `false` as `off` for every `threshold` and
#' `flush_threshold` in a config.
#'
#' Whether a logger is a [LoggerGlue] is not part of the config, but decided by the
#' code that logs. If a config is applied before a package calls
#' [get_logger_glue()], the logger keeps the settings from the config.
#'
#' @section Components:
#' A component definition is a mapping with a `class`, such as `AppenderConsole`.
#' The remaining keys are passed on as arguments to the constructor of that class.
#' For classes from other packages, use `pkg::Class` (e.g.
#' `lgrExtra::AppenderDynatrace`), so that the package is loaded if necessary.
#'
#' For appenders with a buffer, `flush_threshold` is the level that triggers
#' flushing. Use `flush_threshold: off` or leave the value empty to disable flushing
#' by level. If the key is left out, the default of the appender applies.
#'
#' Components can be defined in the sections `layouts`, `filters` and `appenders`
#' and referenced by name, or defined inline where they are used. All references to
#' a named component share the same object.
#'
#' Set `enabled: false` to disable a component. It is not created, and references
#' to it are dropped. Together with environment variables, this can be used
#' to toggle appenders: `enabled: ${METRICS_ENABLED:-false}`. The other
#' environment variables that a disabled component refers to do not have to be set.
#'
#' @section Functions:
#' Functions are given by name: `{ ref: name }` or `{ ref: "pkg::name" }`. This works
#' for filters, `exception_handler` and all constructor arguments of components
#' (e.g. `transform_event` of [LayoutJson]). For `exception_handler`, the name
#' alone is enough. For filters, a name alone refers to an entry of the section
#' `filters`, and for constructor arguments it is an ordinary string. If a config is
#' supplied as an \R `list`, it can also contain functions.
#'
#' A mapping is only treated as a function if `ref` is its only key.
#'
#' @section Environment variables:
#' Strings may contain `${VAR}` or `${VAR:-default}`; the default is used if `VAR` is
#' unset or empty. Use `$${...}` for a literal `${...}`. If a value consists only
#' of a variable, it is converted to a number or boolean if possible, so that
#' `size: ${SIZE}` behaves like `size: 1048576`. Numbers that would be changed by
#' the conversion (e.g. `0012` or `2026.10`) stay `character`. Substituted values are
#' not interpolated again.
#'
#' @section Security:
#' Configs are **trusted input**, like \R scripts. They can create objects of any
#' class from any installed package and refer to any function, and layouts such as
#' [LayoutGlue] evaluate \R code. Do not load configs from sources that you would
#' not run a script from.
#'
#' @name config
#' @seealso [load_config()], [config_schema_file()], [Logger],
#'   `vignette("lgr", package = "lgr")`
#' @examples
#' cfg <- "
#' appenders:
#'   console:
#'     class: AppenderConsole
#'     threshold: ${LOG_LEVEL:-info}
#'
#' loggers:
#'   root:
#'     appenders: console
#'   noisy:
#'     threshold: off
#' "
#'
#' if (requireNamespace("yaml")) {
#'   load_config(cfg)
#'   lgr$info("hello")
#'   get_logger("noisy")$fatal("this is not logged")
#' }
#'
#' # reset to default config
#' get_logger("noisy")$config(NULL)
#' basic_config()
#' @include Logger.R get_logger.R default_functions.R
NULL




# public API ----------------------------------------------------------------

#' Load or validate a logging config
#'
#' `load_config()` configures all loggers as described by a config file. Call it
#' once at the start of a script. It is not meant to be used in packages.
#' `validate_config()` only checks a config, for example in a CI pipeline. See
#' [config] for the format.
#'
#' If `x` is `NULL`, `load_config()` applies the default config, which is given by
#' the option `lgr.default_config` or else the environment variable
#' `LGR_DEFAULT_CONFIG`. If there is none, it calls [basic_config()], so that the
#' same script can run on a machine without a config. Unlike a config,
#' `basic_config()` only resets the root logger.
#'
#' A config is checked before it is applied. If it is not valid, no logger is
#' modified.
#'
#' @param x a `character` scalar (the path to a YAML/JSON file, or a YAML/JSON
#'   string), or a `list` following the format described in [config].
#'
#' @return `load_config()` returns the root logger (invisibly).
#' @export
#'
#' @examples
#' cfg <- list(
#'   loggers = list(
#'     root = list(
#'       threshold = "warn",
#'       appenders = list(class = "AppenderConsole")
#'     )
#'   )
#' )
#'
#' validate_config(cfg)
#' load_config(cfg)
#' lgr$warn("a warning")
#'
#' # apply the default config, or else basic_config()
#' load_config()
load_config <- function(x = NULL) {
  x <- x %||% get_default_config()
  if (is.null(x)) {
    return(invisible(basic_config()))
  }

  plans <- with_config_file(x, resolve_config(prepare_config(x)))
  apply_config(plans)
}




#' @rdname load_config
#' @export
#' @return `validate_config()` returns `TRUE` (invisibly) if `x` is valid,
#'   and throws an informative error otherwise.
validate_config <- function(x) {
  with_config_file(x, prepare_config(x))
  invisible(TRUE)
}




#' Location of the shipped lgr configuration JSON Schema
#'
#' lgr ships a [JSON Schema](https://json-schema.org/) describing its
#' declarative configuration format (see [config]) for use by editors (e.g.
#' the VS Code YAML/JSON Schema extensions) to provide autocompletion and
#' inline validation.
#'
#' @return a `character` scalar: the path to the installed JSON Schema file.
#' @export
#' @examples
#' config_schema_file()
config_schema_file <- function() {
  system.file("lgr-config-schema.json", package = "lgr")
}




# the option takes precedence over the environment variable
get_default_config <- function() {
  envvar <- Sys.getenv("LGR_DEFAULT_CONFIG")
  getOption("lgr.default_config") %||% if (nzchar(envvar)) envvar
}




# read ------------------------------------------------------------------

# read, interpolate and validate
prepare_config <- function(x) {
  res <- normalize_thresholds(interpolate_config(read_config_source(x)))
  validate_config_list(res)
  res
}




read_config_source <- function(x) {
  if (is.list(x)) {
    return(x)
  }

  assert(
    is_scalar_character(x),
    "A config must be a file path, a YAML/JSON string, or a `list`, not ",
    class_fmt(x)
  )

  if (is_config_file(x)) {
    return(parse_config_file(x))
  }

  if (is_config_text(x)) {
    return(parse_config_text(x))
  }

  # a single line is only YAML if it parses to a mapping (e.g. `version: 1`),
  # otherwise it is most likely a mistyped path
  assert_namespace("yaml")
  res <- tryCatch(yaml::read_yaml(text = x), error = function(e) NULL)
  assert(is.list(res), "The config file '", x, "' does not exist.")
  res
}




is_config_text <- function(x) {
  grepl("\n", x) || looks_like_json(x)
}




is_config_file <- function(x) {
  is_scalar_character(x) && !is_config_text(x) && file.exists(x)
}




# add the path of the config file to errors, if `x` is one
with_config_file <- function(x, expr) {
  if (!is_config_file(x)) {
    return(expr)
  }

  tryCatch(
    expr,
    error = function(e) {
      stop(error(
        paste0("Config file '", x, "': ", conditionMessage(e)),
        class = intersect(class(e), c("ConfigInterpolationError", "ConfigValidationError"))
      ))
    }
  )
}




parse_config_file <- function(file) {
  ext <- tolower(tools::file_ext(file))

  if (identical(ext, "json")) {
    if (requireNamespace("jsonlite", quietly = TRUE)) {
      return(simplify_json_arrays(jsonlite::fromJSON(file, simplifyVector = FALSE)))
    }
    assert_namespace("yaml")
    return(yaml::read_yaml(file))
  }

  if (ext %in% c("yaml", "yml")) {
    assert_namespace("yaml")
    return(yaml::read_yaml(file))
  }

  parse_config_text(paste(readLines(file, warn = FALSE), collapse = "\n"))
}




parse_config_text <- function(text) {
  if (looks_like_json(text)) {
    if (requireNamespace("jsonlite", quietly = TRUE)) {
      return(simplify_json_arrays(jsonlite::fromJSON(text, simplifyVector = FALSE)))
    }
    assert_namespace("yaml")
    return(yaml::read_yaml(text = text))
  }

  assert_namespace("yaml")
  yaml::read_yaml(text = text)
}




# turn arrays of same-typed scalars into atomic vectors, like the YAML parser
simplify_json_arrays <- function(x) {
  if (!is.list(x)) {
    return(x)
  }

  if (length(x) && is.null(names(x))) {
    is_type <- function(pred) all(vapply(x, function(e) pred(e) && length(e) == 1L, logical(1)))
    if (is_type(is.character) || is_type(is.numeric) || is_type(is.logical)) {
      return(unlist(x))
    }
  }

  lapply(x, simplify_json_arrays)
}




looks_like_json <- function(x) {
  grepl("^\\s*[\\{\\[]", x)
}




# interpolate -------------------------------------------------------------

INTERP_VAR_RE <- "\\$\\{([A-Za-z_][A-Za-z0-9_]*)(:-([^}]*))?\\}"
INTERP_FULL_RE <- paste0("^", INTERP_VAR_RE, "$")
INTERP_ESCAPE_RE <- "\\$\\$\\{[^}]*\\}"




interpolate_config <- function(x) {
  if (is.list(x)) {
    if (!is.null(x[["class"]]) && !is.null(x[["enabled"]])) {
      x[["enabled"]] <- interpolate_config(x[["enabled"]])
      if (isFALSE(x[["enabled"]])) {
        # a disabled component may refer to variables that are not set
        return(x[c("class", "enabled")])
      }
    }

    for (i in seq_along(x)) {
      # `x[[i]] <- NULL` would delete the element
      x[i] <- list(interpolate_config(x[[i]]))
    }
    return(x)
  }

  if (is.character(x)) {
    if (identical(length(x), 1L)) {
      # a scalar value may be fully coerced to a non-character type (see
      # `coerce_interpolated()`)
      return(interpolate_string(x))
    }

    # elements of a multi-element character vector (e.g. a bare list of
    # appender/filter name references) stay character even if a single
    # element would otherwise be eligible for numeric/boolean coercion
    return(vapply(x, function(s) {
      r <- interpolate_string(s)
      if (!is.character(r)) as.character(r) else r
    }, character(1), USE.NAMES = FALSE))
  }

  x
}




# YAML parsers read an unquoted `off` as `FALSE`
normalize_thresholds <- function(x) {
  if (!is.list(x)) {
    return(x)
  }

  for (i in seq_along(x)) {
    is_off <- isTRUE(names(x)[i] %in% c("threshold", "flush_threshold")) && isFALSE(x[[i]])
    x[i] <- list(if (is_off) "off" else normalize_thresholds(x[[i]]))
  }
  x
}




interpolate_string <- function(s) {
  # all matches are substituted in a single pass, so that `${...}` inside of a
  # substituted value is never interpreted
  m <- gregexpr(paste0(INTERP_ESCAPE_RE, "|", INTERP_VAR_RE), s, perl = TRUE)
  tokens <- regmatches(s, m)[[1]]
  if (!length(tokens)) {
    return(s)
  }

  is_single_var <- grepl(INTERP_FULL_RE, s, perl = TRUE)
  regmatches(s, m) <- list(vapply(tokens, interpolate_token, character(1)))

  if (is_single_var) coerce_interpolated(s) else s
}




interpolate_token <- function(token) {
  if (startsWith(token, "$$")) {
    return(substring(token, 2))
  }

  parts <- regmatches(token, regexec(INTERP_VAR_RE, token, perl = TRUE))[[1]]
  val <- Sys.getenv(parts[[2]], unset = "")
  if (nzchar(val)) {
    return(val)
  }

  if (!nzchar(parts[[3]])) {
    stop(ConfigInterpolationError(sprintf(
      "Environment variable '%s' is not set and no default was given.",
      parts[[2]]
    )))
  }
  parts[[4]]
}




coerce_interpolated <- function(x) {
  if (grepl("^-?[0-9]+(\\.[0-9]+)?$", x)) {
    num <- as.numeric(x)
    # keep values such as "0012" or "2026.10" that a number cannot represent
    if (identical(format(num, digits = 15, scientific = FALSE), x)) {
      return(num)
    }
  }
  if (tolower(x) %in% c("true", "false")) {
    return(toupper(x) == "TRUE")
  }
  x
}




ConfigInterpolationError <- function(message) {
  error(message, "ConfigInterpolationError")
}




# validate ------------------------------------------------------------------

CONFIG_TOP_LEVEL_KEYS <- c("version", "layouts", "filters", "appenders", "loggers")
CONFIG_LOGGER_KEYS <- c("threshold", "appenders", "filters", "propagate", "exception_handler")


validate_config_list <- function(x) {
  errs <- new_config_errors()

  if (!is.list(x) || (length(x) && is.null(names(x)))) {
    errs$add("<root>", paste0("Config must be a mapping (named list), not ", class_fmt(x)))
    errs$throw_if_any()
  }

  for (k in setdiff(names(x), CONFIG_TOP_LEVEL_KEYS)) {
    errs$add(k, sprintf("Unknown top-level key '%s'.", k), did_you_mean(k, CONFIG_TOP_LEVEL_KEYS))
  }

  if (!is.null(x[["version"]])) {
    v <- x[["version"]]
    if (!(is_scalar(v) && isTRUE(suppressWarnings(as.numeric(v)) == 1))) {
      errs$add("version", sprintf("Only 'version: 1' is supported, not '%s'.", preview_object(v)))
    }
  }

  defs <- config_component_defs(x)

  for (type in names(defs)) {
    section <- defs[[type]]
    if (!is.list(section) || (length(section) && is.null(names(section)))) {
      errs$add(type, sprintf("'%s' must be a named mapping of component definitions.", type))
      defs[[type]] <- list()
      next
    }
    for (nm in names(section)) {
      validate_component_def(section[[nm]], paste0(type, ".", nm), defs, errs, type = type)
    }
  }

  loggers <- x[["loggers"]] %||% list()
  if (!is.list(loggers) || (length(loggers) && is.null(names(loggers)))) {
    errs$add("loggers", "'loggers' must be a named mapping from logger name to logger definition.")
    loggers <- list()
  }
  for (nm in names(loggers)) {
    validate_logger_def(loggers[[nm]], paste0("loggers.", nm), defs, errs)
  }

  validate_component_graph(defs, errs)

  errs$throw_if_any()

  if (!any(vapply(loggers, function(def) "appenders" %in% names(def), logical(1)))) {
    warning(
      "The config attaches no appenders to any logger, so nothing will be logged. ",
      "Set `appenders: []` for the root logger if this is intended.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}




config_component_defs <- function(x) {
  list(
    layouts = x[["layouts"]] %||% list(),
    filters = x[["filters"]] %||% list(),
    appenders = x[["appenders"]] %||% list()
  )
}




# `type` is the section that this kind of component belongs to
validate_component_def <- function(def, path, defs, errs, type) {
  if (!is.list(def) || is.null(def[["class"]])) {
    errs$add(path, "A component definition must be a mapping containing a `class` key.")
    return(invisible())
  }

  if (!is_scalar_character(def[["class"]])) {
    errs$add(paste0(path, ".class"), "`class` must be a character scalar.")
  }

  if (!is.null(def[["enabled"]]) && !is_scalar_bool(def[["enabled"]])) {
    errs$add(paste0(path, ".enabled"), "Expected a boolean (true/false).")
  }

  if (identical(type, "appenders")) {
    validate_threshold(def[["threshold"]], paste0(path, ".threshold"), errs)
    validate_threshold(def[["flush_threshold"]], paste0(path, ".flush_threshold"), errs)
  }

  if (!is.null(def[["layout"]])) {
    validate_layout_field(def[["layout"]], paste0(path, ".layout"), defs, errs)
  }
  if (!is.null(def[["filters"]])) {
    validate_filters_field(def[["filters"]], paste0(path, ".filters"), defs, errs)
  }
  if (!is.null(def[["appenders"]])) {
    validate_appenders_field(def[["appenders"]], paste0(path, ".appenders"), defs, errs)
  }

  for (nm in setdiff(names(def), CONFIG_COMPONENT_STRUCTURAL_KEYS)) {
    if (is_function_ref(def[[nm]])) {
      validate_function_value(def[[nm]], paste0(path, ".", nm), errs)
    }
  }

  invisible()
}


CONFIG_COMPONENT_STRUCTURAL_KEYS <- c("class", "layout", "filters", "appenders", "enabled")




# any other mapping in the position of a constructor argument (e.g.
# `transform_event_names`) is passed on as it is
is_function_ref <- function(x) {
  is.list(x) && identical(names(x), "ref")
}




validate_threshold <- function(x, path, errs) {
  if (!is.null(x) && !is_threshold(x)) {
    errs$add(path, sprintf("Invalid threshold '%s'.", preview_object(x)))
  }
  invisible()
}




validate_layout_field <- function(x, path, defs, errs) {
  if (is_scalar_character(x)) {
    if (!x %in% names(defs$layouts)) {
      errs$add(path, sprintf("Unknown layout reference '%s'.", x), did_you_mean(x, names(defs$layouts)))
    }
  } else if (is.list(x) && !is.null(x[["class"]])) {
    validate_component_def(x, path, defs, errs, type = "layouts")
  } else {
    errs$add(path, "`layout` must be a name reference or an inline definition with `class`.")
  }
  invisible()
}




validate_appenders_field <- function(x, path, defs, errs) {
  entries <- normalize_appender_entries(x)
  multi <- length(entries) > 1 || is.list(x)

  for (i in seq_along(entries)) {
    e <- entries[[i]]
    p <- if (multi) sprintf("%s[%d]", path, i - 1L) else path

    if (is_scalar_character(e)) {
      if (!e %in% names(defs$appenders)) {
        errs$add(p, sprintf("Unknown appender reference '%s'.", e), did_you_mean(e, names(defs$appenders)))
      }
    } else if (is.list(e)) {
      validate_component_def(e, p, defs, errs, type = "appenders")
    } else {
      errs$add(p, "Appender entries must be a name reference or an inline component definition.")
    }
  }
  invisible()
}




validate_filters_field <- function(x, path, defs, errs) {
  entries <- normalize_filter_entries(x)
  multi <- length(entries) > 1 || is.list(x)

  for (i in seq_along(entries)) {
    e <- entries[[i]]
    p <- if (multi) sprintf("%s[%d]", path, i - 1L) else path

    if (is_scalar_character(e)) {
      if (!e %in% names(defs$filters)) {
        errs$add(p, sprintf("Unknown filter reference '%s'.", e), did_you_mean(e, names(defs$filters)))
      }
    } else if (is.list(e) && !is.null(e[["class"]])) {
      validate_component_def(e, p, defs, errs, type = "filters")
    } else {
      validate_function_value(e, p, errs)
    }
  }
  invisible()
}




validate_function_value <- function(x, path, errs) {
  if (is.function(x)) {
    return(invisible())
  }

  if (is_function_ref(x)) {
    if (!is_scalar_character(x[["ref"]])) {
      errs$add(paste0(path, ".ref"), "`ref` must be a character scalar naming a function.")
    }
  } else if (is.list(x) && "code" %in% names(x)) {
    errs$add(path, paste(
      "Inline R code (`code`) is not supported.",
      "Refer to a function by name instead: `{ ref: \"pkg::name\" }`."
    ))
  } else {
    errs$add(path, "Expected a reference to a function: `{ ref: \"pkg::name\" }`.")
  }
  invisible()
}




validate_logger_def <- function(def, path, defs, errs) {
  if (is.null(def)) {
    # an empty YAML key; equivalent to a definition without any settings
    return(invisible())
  }

  if (!is.list(def) || (length(def) && is.null(names(def)))) {
    errs$add(path, "A logger definition must be a mapping.")
    return(invisible())
  }

  for (k in setdiff(names(def), CONFIG_LOGGER_KEYS)) {
    errs$add(paste0(path, ".", k), sprintf("Unknown key '%s' in logger definition.", k), did_you_mean(k, CONFIG_LOGGER_KEYS))
  }

  validate_threshold(def[["threshold"]], paste0(path, ".threshold"), errs)

  if (!is.null(def[["propagate"]]) && !is_scalar_bool(def[["propagate"]])) {
    errs$add(paste0(path, ".propagate"), "Expected a boolean (true/false).")
  }

  if (!is.null(def[["appenders"]])) {
    validate_appenders_field(def[["appenders"]], paste0(path, ".appenders"), defs, errs)
  }
  if (!is.null(def[["filters"]])) {
    validate_filters_field(def[["filters"]], paste0(path, ".filters"), defs, errs)
  }

  handler <- def[["exception_handler"]]
  if (!is.null(handler) && !is_scalar_character(handler)) {
    validate_function_value(handler, paste0(path, ".exception_handler"), errs)
  }

  invisible()
}




validate_component_graph <- function(defs, errs) {
  validate_reference_graph(defs$appenders, "appenders", errs)
  validate_reference_graph(defs$filters, "filters", errs)
}




validate_reference_graph <- function(components, field, errs) {
  adj <- lapply(components, function(def) {
    if (is.list(def)) referenced_component_names(def[[field]], field)
  })
  names(adj) <- names(components)

  visited <- character(0)

  dfs <- function(node, path_stack) {
    if (node %in% path_stack) {
      cyc <- c(path_stack[seq(which(path_stack == node), length(path_stack))], node)
      errs$add(
        paste0(field, ".", node),
        sprintf("Cyclic %s reference detected: %s", field, paste(cyc, collapse = " -> "))
      )
      return(invisible())
    }
    if (node %in% visited) {
      return(invisible())
    }
    visited[[length(visited) + 1]] <<- node

    for (nb in adj[[node]] %||% character(0)) {
      if (nb %in% names(adj)) {
        dfs(nb, c(path_stack, node))
      }
    }
  }

  for (nm in names(adj)) {
    dfs(nm, character(0))
  }
  invisible()
}




# `field` is "appenders" or "filters": the field within a component definition
# that may hold further references of the same kind, so that self-references
# among named `appenders`/`filters` components can be detected before resolving.
referenced_component_names <- function(x, field) {
  if (is.character(x)) {
    return(x)
  }
  if (!is.list(x) || (identical(field, "filters") && is_function_ref(x))) {
    return(character(0))
  }
  if (!is.null(x[["class"]])) {
    return(referenced_component_names(x[[field]], field))
  }
  as.character(unlist(lapply(x, referenced_component_names, field = field)))
}




# a single component definition is the same as a list that contains only that
normalize_appender_entries <- function(x) {
  if (is.list(x) && is.null(x[["class"]])) x else if (is.character(x)) as.list(x) else list(x)
}




normalize_filter_entries <- function(x) {
  is_function_value <- is.list(x) && (identical(names(x), "ref") || identical(names(x), "code"))
  if (is_function_value) list(x) else normalize_appender_entries(x)
}




# error collection ----------------------------------------------------------

new_config_errors <- function() {
  self <- new.env()
  self$items <- list()

  self$add <- function(path, message, suggestion = NULL) {
    if (!is.null(suggestion)) {
      message <- paste0(message, " Did you mean '", suggestion, "'?")
    }
    self$items[[length(self$items) + 1L]] <- list(path = path, message = message)
    invisible()
  }

  self$throw_if_any <- function() {
    if (!length(self$items)) {
      return(invisible())
    }
    lines <- vapply(
      self$items,
      function(it) sprintf("  - [%s] %s", it$path, it$message),
      character(1)
    )
    stop(ConfigValidationError(paste(
      c(sprintf("Invalid lgr config (%d issue(s)):", length(self$items)), lines),
      collapse = "\n"
    )))
  }

  self
}




ConfigValidationError <- function(message) {
  error(message, "ConfigValidationError")
}




did_you_mean <- function(x, choices) {
  choices <- setdiff(choices, x)
  if (!length(choices)) {
    return(NULL)
  }
  d <- utils::adist(x, choices)[1, ]
  best <- choices[[which.min(d)]]
  if (min(d) <= max(2, floor(nchar(x) / 3))) {
    best
  } else {
    NULL
  }
}




# resolve ---------------------------------------------------------------

# construct all components and return the settings for each logger. This may fail,
# so it happens before any logger is modified.
resolve_config <- function(parsed) {
  defs <- config_component_defs(parsed)
  resolvers <- new_config_resolvers(defs)

  # eagerly resolve every named component so that definition errors surface
  # even for components that no logger currently references
  for (type in names(defs)) {
    for (nm in names(defs[[type]])) {
      resolvers$resolve_named(type, nm)
    }
  }

  loggers_cfg <- parsed[["loggers"]] %||% list()
  # the root logger is always configured
  loggers_cfg[["root"]] <- loggers_cfg[["root"]] %||% list()

  plans <- lapply(names(loggers_cfg), function(nm) {
    def <- loggers_cfg[[nm]] %||% list()
    path <- paste0("loggers.", nm)

    # only the root logger must have a threshold. It is a fixed value, because
    # `lgr.default_threshold` has no effect on configs.
    threshold <- def[["threshold"]] %||% if (identical(nm, "root")) 400L

    list(
      threshold = if (!is.null(threshold)) standardize_threshold(threshold),
      appenders = resolve_appenders_field(def[["appenders"]] %||% list(), paste0(path, ".appenders"), resolvers),
      filters = resolve_filters_field(def[["filters"]] %||% list(), paste0(path, ".filters"), resolvers),
      propagate = def[["propagate"]] %||% TRUE,
      exception_handler = resolve_function_value(
        def[["exception_handler"]] %||% default_exception_handler,
        paste0(path, ".exception_handler")
      )
    )
  })

  setNames(plans, names(loggers_cfg))
}




new_config_resolvers <- function(defs) {
  cache <- list(appenders = list(), layouts = list(), filters = list())
  stack <- list(appenders = character(0), layouts = character(0), filters = character(0))

  self <- new.env()

  self$resolve_named <- function(type, name) {
    if (!is.null(cache[[type]][[name]])) {
      return(cache[[type]][[name]])
    }

    assert(name %in% names(defs[[type]]), "Unknown `", type, "` reference: '", name, "'")
    assert(!(name %in% stack[[type]]), "Cyclic reference detected in `", type, "`: ", name)

    stack[[type]] <<- c(stack[[type]], name)
    res <- instantiate_component(defs[[type]][[name]], paste0(type, ".", name), self)
    stack[[type]] <<- setdiff(stack[[type]], name)

    cache[[type]][[name]] <<- res
    res
  }

  self
}




# returns `NULL` for disabled components
instantiate_component <- function(def, path, resolvers) {
  if (isFALSE(def[["enabled"]])) {
    return(NULL)
  }

  ctor <- get0_R6Class(def[["class"]])
  assert(!is.null(ctor), "Could not resolve R6 constructor '", def[["class"]], "' at '", path, "'.")

  args <- def[setdiff(names(def), c("class", "enabled"))]
  # an empty `layout:`/`filters:`/`appenders:` key is the same as none
  args <- args[!(names(args) %in% c("layout", "filters", "appenders") & vapply(args, is.null, logical(1)))]

  if (!is.null(args[["layout"]])) {
    args[["layout"]] <- resolve_layout_field(args[["layout"]], paste0(path, ".layout"), resolvers)
  }
  if (!is.null(args[["filters"]])) {
    args[["filters"]] <- resolve_filters_field(args[["filters"]], paste0(path, ".filters"), resolvers)
  }
  if (!is.null(args[["appenders"]])) {
    args[["appenders"]] <- resolve_appenders_field(args[["appenders"]], paste0(path, ".appenders"), resolvers)
  }

  for (nm in setdiff(names(args), CONFIG_COMPONENT_STRUCTURAL_KEYS)) {
    if (is_function_ref(args[[nm]])) {
      args[[nm]] <- resolve_function_value(args[[nm]], paste0(path, ".", nm))
    }
  }

  do.call(ctor$new, args)
}




resolve_layout_field <- function(x, path, resolvers) {
  if (is_scalar_character(x)) {
    return(resolvers$resolve_named("layouts", x))
  }
  instantiate_component(x, path, resolvers)
}




resolve_appenders_field <- function(x, path, resolvers) {
  entries <- normalize_appender_entries(x)
  res <- lapply(entries, function(e) {
    if (is_scalar_character(e)) {
      resolvers$resolve_named("appenders", e)
    } else {
      instantiate_component(e, path, resolvers)
    }
  })
  names(res) <- config_entry_names(entries)
  res <- res[!vapply(res, is.null, logical(1))]

  for (e in res) {
    assert(inherits(e, "Appender"), "`appenders` must be Appenders, not ", class_fmt(e))
  }
  res
}




# entries are named after their key in a mapping, or the component they reference
config_entry_names <- function(entries) {
  keys <- names(entries) %||% rep("", length(entries))
  refs <- vapply(entries, function(e) if (is_scalar_character(e)) e else "", character(1))
  ifelse(nzchar(keys), keys, refs)
}




resolve_filters_field <- function(x, path, resolvers) {
  entries <- normalize_filter_entries(x)
  res <- lapply(entries, function(e) {
    if (is_scalar_character(e)) {
      resolvers$resolve_named("filters", e)
    } else if (is.list(e) && !is.null(e[["class"]])) {
      instantiate_component(e, path, resolvers)
    } else {
      resolve_function_value(e, path)
    }
  })
  nms <- config_entry_names(entries)
  if (any(nzchar(nms))) {
    names(res) <- nms
  }
  # also checks the filters, so that invalid ones fail before anything is applied
  standardize_filters_list(res[!vapply(res, is.null, logical(1))])
}




# `x` is a function, `{ ref: <name> }` or the name of a function
resolve_function_value <- function(x, path) {
  if (is.function(x)) {
    return(x)
  }

  name <- if (is.list(x)) x[["ref"]] else x
  res <- get0_function(name)
  assert(!is.null(res), "Could not resolve function reference '", name, "' at '", path, "'.")
  res
}




get0_R6Class <- function(x) {
  assert(is_scalar_character(x))

  if (grepl("::", x, fixed = TRUE)) {
    parts <- strsplit(x, "::", fixed = TRUE)[[1]]
    assert(length(parts) == 2L, "Invalid namespaced constructor: '", x, "'")
    pkg <- parts[[1]]
    cls <- parts[[2]]
    load_config_namespace(pkg, paste0("constructor '", x, "'"))
    res <- get0(cls, envir = asNamespace(pkg), inherits = FALSE)

    if (R6::is.R6Class(res)) {
      return(res)
    }
    return(NULL)
  }

  res <- get0(x, envir = parent.env(environment()))
  if (R6::is.R6Class(res)) {
    return(res)
  }

  for (ns in loadedNamespaces()) {
    res <- get0(x, envir = asNamespace(ns), inherits = FALSE)
    if (R6::is.R6Class(res)) {
      return(res)
    }
  }

  NULL
}




load_config_namespace <- function(pkg, what) {
  tryCatch(
    loadNamespace(pkg),
    error = function(e) {
      stop(
        "Package '", pkg, "' is required for ", what, " but could not be loaded: ",
        conditionMessage(e), call. = FALSE
      )
    }
  )
}




get0_function <- function(x) {
  assert(is_scalar_character(x))

  if (grepl("::", x, fixed = TRUE)) {
    parts <- strsplit(x, "::", fixed = TRUE)[[1]]
    assert(length(parts) == 2L, "Invalid namespaced function reference: '", x, "'")
    pkg <- parts[[1]]
    nm <- parts[[2]]
    load_config_namespace(pkg, paste0("function reference '", x, "'"))
    res <- get0(nm, envir = asNamespace(pkg), inherits = FALSE)
    if (is.function(res)) {
      return(res)
    }
    return(NULL)
  }

  res <- get0(x, envir = parent.env(environment()))
  if (is.function(res)) {
    return(res)
  }

  for (ns in loadedNamespaces()) {
    res <- get0(x, envir = asNamespace(ns), inherits = FALSE)
    if (is.function(res)) {
      return(res)
    }
  }

  NULL
}




# apply -----------------------------------------------------------------

apply_config <- function(plans) {
  for (nm in setdiff(ls(envir = loggers, all.names = TRUE), names(plans))) {
    get_logger(nm)$config(NULL)
  }

  for (nm in names(plans)) {
    plan <- plans[[nm]]
    lg <- get_logger(nm)

    if (is_virgin_Logger(lg)) {
      # a logger without any settings was most likely created just now, so
      # `get_logger_glue()` may still upgrade it to a `LoggerGlue`
      lg$.__enclos_env__$private$.created_by_config <- TRUE
    }

    lg$set_threshold(plan$threshold)
    lg$set_appenders(plan$appenders)
    lg$set_propagate(plan$propagate)
    lg$set_filters(plan$filters)
    lg$set_exception_handler(plan$exception_handler)
  }

  invisible(get_logger("root"))
}
