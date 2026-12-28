# all tests start and end with unconfigured loggers
local_clean_loggers <- function(env = parent.frame()) {
  reset <- function() {
    for (nm in setdiff(ls(envir = loggers), "root")) get_logger(nm, reset = TRUE)
    remove_all_loggers()
    lgr$config(NULL)
  }
  reset()
  withr::defer(reset(), envir = env)
}


root_config <- function(...) {
  list(loggers = list(root = list(..., appenders = list())))
}


local_config_file <- function(lines, env = parent.frame()) {
  withr::local_tempfile(lines = lines, fileext = ".yaml", .local_envir = env)
}


# complete logging state --------------------------------------------------------

test_that("loggers that are not listed are reset", {
  local_clean_loggers()
  lg <- get_logger("mypkg")

  load_config(list(loggers = list(mypkg = list(
    threshold = "trace",
    propagate = FALSE,
    appenders = list(class = "AppenderBuffer"),
    filters = list(class = "FilterForceLevel", level = "info")
  ))))
  expect_identical(lg$threshold, 600L)
  expect_length(lg$appenders, 1)

  load_config(root_config())
  expect_true(is_virgin_Logger(lg))
})


test_that("the root logger is reset if it is not listed", {
  local_clean_loggers()
  basic_config(threshold = "trace")

  load_config(list(
    appenders = list(file = list(class = "AppenderBuffer")),
    loggers = list(mypkg = list(appenders = "file"))
  ))
  expect_length(lgr$appenders, 0)
  expect_identical(lgr$threshold, 400L)
  expect_named(get_logger("mypkg")$appenders, "file")
})


test_that("omitted settings of a listed logger are reset", {
  local_clean_loggers()
  basic_config()

  expect_warning(
    load_config(list(loggers = list(root = list(threshold = "warn")))),
    "attaches no appenders"
  )
  expect_identical(lgr$threshold, 300L)
  expect_length(lgr$appenders, 0)
})


test_that("a warning is given only if no logger has an appenders key", {
  local_clean_loggers()
  no_appenders <- list(loggers = list(root = list(threshold = "debug")))

  expect_warning(validate_config(no_appenders), "attaches no appenders")
  expect_warning(load_config(no_appenders), "attaches no appenders")
  expect_identical(lgr$threshold, 500L)

  expect_no_warning(load_config("loggers:\n  root:\n    appenders: []\n"))
  expect_no_warning(load_config(list(
    appenders = list(con = list(class = "AppenderConsole", enabled = FALSE)),
    loggers = list(root = list(appenders = "con"))
  )))
  expect_length(lgr$appenders, 0)
})


# logger objects ----------------------------------------------------------------

test_that("references to existing loggers stay valid", {
  skip_if_not_installed("glue")
  local_clean_loggers()
  lg <- get_logger_glue("mypkg")

  load_config(root_config())
  expect_identical(get_logger("mypkg"), lg)

  load_config(list(loggers = list(mypkg = list(
    threshold = "warn", appenders = list(buf = list(class = "AppenderBuffer"))
  ))))
  expect_identical(get_logger("mypkg"), lg)
  expect_s3_class(lg, "LoggerGlue")
  expect_identical(lg$threshold, 300L)

  x <- "message"
  lg$warn("a {x}")
  expect_identical(lg$appenders$buf$buffer_events[[1]]$msg, "a message")
})


test_that("get_logger_glue() upgrades loggers that were created by a config", {
  skip_if_not_installed("glue")
  local_clean_loggers()
  cfg <- list(
    appenders = list(buf = list(class = "AppenderBuffer")),
    loggers = list(mypkg = list(threshold = "warn", appenders = "buf", propagate = FALSE))
  )
  # a repeated config must not prevent the upgrade
  load_config(cfg)
  load_config(cfg)

  lg <- get_logger_glue("mypkg")
  expect_s3_class(lg, "LoggerGlue")
  expect_identical(lg$threshold, 300L)
  expect_false(lg$propagate)
  expect_named(lg$appenders, "buf")
})


test_that("removed keys are rejected", {
  expect_error(
    validate_config(list(loggers = list(a = list(enabled = FALSE)))),
    "loggers.a.enabled.*Unknown key 'enabled'"
  )
  expect_error(
    validate_config(list(loggers = list(a = list(class = "LoggerGlue")))),
    "loggers.a.class.*Unknown key 'class'"
  )
  expect_error(
    validate_config(list(disable_existing_loggers = TRUE)),
    "Unknown top-level key 'disable_existing_loggers'"
  )
})


# thresholds --------------------------------------------------------------------

test_that("unquoted off silences a logger", {
  local_clean_loggers()

  for (off in c("off", "'off'", "false")) {
    load_config(sprintf(
      "appenders:
  buf: {class: AppenderBuffer}
loggers:
  root: {appenders: buf}
  noisy: {threshold: %s}
", off))
    get_logger("noisy")$fatal("hidden")
    get_logger("noisy/child")$fatal("hidden")
    get_logger("other")$fatal("visible")

    events <- lgr$appenders$buf$buffer_events
    expect_length(events, 1)
    expect_identical(events[[1]]$msg, "visible")
  }
})


test_that("off is accepted for named and inline appenders", {
  local_clean_loggers()
  load_config("
appenders:
  named: {class: AppenderBuffer, threshold: off}
loggers:
  root:
    appenders:
      inline: {class: AppenderBuffer, threshold: off}
  a: {appenders: named}
")
  expect_identical(lgr$appenders$inline$threshold, 0L)
  expect_identical(get_logger("a")$appenders$named$threshold, 0L)
})


test_that("invalid thresholds are rejected", {
  expect_error(
    validate_config("loggers: {a: {threshold: on}}\n"),
    "loggers.a.threshold.*Invalid threshold"
  )
  expect_error(
    validate_config("appenders: {con: {class: AppenderConsole, threshold: on}}\n"),
    "appenders.con.threshold.*Invalid threshold"
  )
  expect_error(
    validate_config("loggers: {a: {appenders: [{class: AppenderConsole, threshold: loud}]}}\n"),
    "loggers.a.appenders\\[0\\].threshold.*Invalid threshold"
  )
})


test_that("flush_threshold accepts off and empty values", {
  local_clean_loggers()

  for (off in c("off", "'off'", "false", "")) {
    load_config(sprintf(
      "appenders:
  buf: {class: AppenderBuffer, flush_threshold: %s}
loggers:
  root: {appenders: buf}
", off))
    buf <- lgr$appenders$buf
    expect_identical(buf$flush_threshold, if (nzchar(off)) 0L, info = off)

    lgr$fatal("stays in the buffer")
    expect_length(buf$buffer_events, 1)
  }
})


test_that("invalid flush thresholds are rejected", {
  for (x in c("on", "eror")) {
    expect_error(
      validate_config(sprintf(
        "appenders: {buffer: {class: AppenderBuffer, flush_threshold: %s}}\nloggers: {}\n", x
      )),
      "appenders.buffer.flush_threshold.*Invalid threshold",
      class = "ConfigValidationError"
    )
  }
})


# functions ---------------------------------------------------------------------

test_that("LayoutGlue can be used like any other layout", {
  skip_if_not_installed("glue")
  local_clean_loggers()
  load_config(list(loggers = list(root = list(appenders = list(
    con = list(class = "AppenderConsole", layout = list(class = "LayoutGlue", fmt = "<{msg}>"))
  )))))
  expect_output(lgr$info("hello"), "<hello>")
})


test_that("the key code has no special meaning in constructor arguments", {
  skip_if_not_installed("jsonlite")
  local_clean_loggers()
  file <- withr::local_tempfile()
  load_config(list(
    layouts = list(json = list(class = "LayoutJson", transform_event_names = list(code = "eventCode"))),
    appenders = list(file = list(class = "AppenderFile", file = file, layout = "json")),
    loggers = list(root = list(appenders = "file"))
  ))
  lgr$info("hello", eventCode = "${A}")
  res <- jsonlite::fromJSON(readLines(file))
  expect_identical(res$code, "${A}")
  expect_null(res$eventCode)
})


test_that("inline code is rejected with a reference to ref", {
  code <- list(code = "function(event) TRUE")
  expect_error(
    validate_config(list(loggers = list(a = list(exception_handler = code)))),
    "loggers.a.exception_handler.*ref"
  )
  expect_error(
    validate_config(list(loggers = list(a = list(filters = code)))),
    "loggers.a.filters.*ref"
  )
  expect_error(
    validate_config(list(loggers = list(a = list(filters = list(code))))),
    "loggers.a.filters.*ref"
  )
})


test_that("function references are resolved for filters and exception handlers", {
  local_clean_loggers()
  assign("test_filter", function(event) TRUE, envir = globalenv())
  withr::defer(rm("test_filter", envir = globalenv()))

  load_config("
loggers:
  root:
    appenders: []
    filters: {ref: test_filter}
    exception_handler: lgr::default_exception_handler
")
  expect_identical(lgr$filters[[1]], get("test_filter", envir = globalenv()))
  expect_identical(lgr$exception_handler, default_exception_handler)
})


test_that("an unresolved function reference is reported with its path", {
  for (handler in list("lgr::nope", list(ref = "lgr::nope"))) {
    expect_error(
      load_config(list(loggers = list(a = list(exception_handler = handler, appenders = list())))),
      "lgr::nope.*loggers.a.exception_handler"
    )
  }
})


test_that("functions in a list config are passed on to constructors", {
  local_clean_loggers()
  f <- function(event) event$values
  load_config(list(loggers = list(root = list(appenders = list(
    class = "AppenderConsole", layout = list(class = "LayoutJson", transform_event = f)
  )))))
  expect_identical(lgr$appenders[[1]]$layout$transform_event, f)
})


# disabled components -----------------------------------------------------------

test_that("disabled components may refer to variables that are not set", {
  local_clean_loggers()
  withr::local_envvar(LGR_T_ENABLED = NA, LGR_T_FILE = NA)
  def <- "{class: AppenderFile, enabled: '${LGR_T_ENABLED:-false}', file: '${LGR_T_FILE}'}"
  named <- sprintf("appenders:\n  a: %s\nloggers:\n  root:\n    appenders: [a]\n", def)
  inline <- sprintf("loggers:\n  root:\n    appenders:\n      - %s\n", def)

  for (cfg in c(named, inline)) {
    load_config(cfg)
    expect_length(lgr$appenders, 0)
  }

  withr::local_envvar(LGR_T_ENABLED = "true")
  for (cfg in c(named, inline)) {
    expect_error(load_config(cfg), "LGR_T_FILE", class = "ConfigInterpolationError")
  }
})


test_that("a disabled layout is not constructed", {
  local_clean_loggers()
  load_config(list(loggers = list(root = list(appenders = list(
    class = "AppenderConsole", layout = list(class = "NoSuchLayout", enabled = FALSE)
  )))))
  expect_s3_class(lgr$appenders[[1]]$layout, "LayoutFormat")
})


# errors ------------------------------------------------------------------------

test_that("errors name the config file", {
  expect_file_error <- function(lines, regexp, class = NULL) {
    file <- local_config_file(lines)
    err <- expect_error(load_config(file), regexp, class = class)
    expect_match(conditionMessage(err), basename(file), fixed = TRUE)
  }

  expect_file_error("loggers: [", "Config file")
  expect_file_error(
    "loggers: {root: {threshold: '${LGR_T_UNSET}'}}", "LGR_T_UNSET", "ConfigInterpolationError"
  )
  expect_file_error(
    "loggers: {root: {propogate: true}}", "loggers.root.propogate", "ConfigValidationError"
  )
  expect_file_error(
    "loggers: {root: {appenders: {class: AppenderBuffer, no_such_arg: 1}}}", "no_such_arg|unused"
  )

  file <- local_config_file("foo: 1")
  expect_error(validate_config(file), basename(file), fixed = TRUE)
})


# load_config() and $config() -----------------------------------------------------

test_that("load_config() accepts files, text and lists", {
  local_clean_loggers()
  text <- "loggers:\n  root:\n    threshold: warn\n    appenders: []\n"

  for (x in list(local_config_file(text), text, root_config(threshold = "warn"))) {
    lgr$config(NULL)
    res <- withVisible(load_config(x))
    expect_false(res$visible)
    expect_identical(res$value, lgr)
    expect_identical(lgr$threshold, 300L)
  }
})


test_that("$config() refers to load_config() for anything but a list of settings", {
  local_clean_loggers()
  lg <- get_logger("a")
  expect_error(lgr$config(root_config()), "load_config()", fixed = TRUE)
  expect_error(lg$config(root_config()), "load_config()", fixed = TRUE)
  expect_error(lg$config("lgr.yaml"), "load_config()", fixed = TRUE)
  expect_error(lgr$config("lgr.yaml"), "load_config()", fixed = TRUE)
  expect_error(lgr$config("loggers: {root: {appenders: []}}\n"), "load_config()", fixed = TRUE)
  expect_error(lg$config(42), "load_config()", fixed = TRUE)
})


test_that("lists that are not a config are rejected", {
  expect_error(load_config(list(threshold = "info")), "Unknown top-level key 'threshold'")
  expect_error(load_config(list(AppenderBuffer$new())), "must be a mapping")
  expect_error(load_config(list(appenders = AppenderBuffer$new())), "must be a named mapping")
  expect_error(load_config(list(appenders = list(a = "AppenderConsole"))), "containing a `class`")
  expect_error(load_config(42), "file path")
})


# default config ----------------------------------------------------------------

test_that("load_config() without arguments applies the default config", {
  local_clean_loggers()
  envvar <- local_config_file("loggers: {root: {threshold: warn, appenders: []}}")
  option <- local_config_file("loggers: {root: {threshold: error, appenders: []}}")

  withr::local_options(lgr.default_config = NULL)
  withr::local_envvar(LGR_DEFAULT_CONFIG = envvar)
  expect_identical(load_config()$threshold, 300L)

  # the option takes precedence
  withr::local_options(lgr.default_config = option)
  expect_identical(load_config()$threshold, 200L)
})


test_that("load_config() falls back to basic_config() if there is no default config", {
  local_clean_loggers()
  withr::local_options(lgr.default_config = NULL)
  withr::local_envvar(LGR_DEFAULT_CONFIG = NA)
  other <- get_logger("other")$set_threshold("fatal")

  res <- withVisible(load_config())
  expect_false(res$visible)
  expect_identical(res$value, lgr)
  expect_named(lgr$appenders, "console")
  expect_identical(other$threshold, 100L)
})


test_that("a default config that cannot be applied is an error", {
  local_clean_loggers()
  basic_config(threshold = "fatal")
  withr::local_options(lgr.default_config = NULL)

  withr::local_envvar(LGR_DEFAULT_CONFIG = "path/to/nofile.yaml")
  expect_error(load_config(), "path/to/nofile.yaml")

  invalid <- local_config_file("Logger: {threshold: info}")
  withr::local_envvar(LGR_DEFAULT_CONFIG = invalid)
  expect_error(load_config(), basename(invalid), fixed = TRUE)

  expect_identical(lgr$threshold, 100L)
  expect_length(lgr$appenders, 1)
})


# default threshold ---------------------------------------------------------------

test_that("the default threshold applies unless there is a config or a threshold", {
  local_clean_loggers()
  withr::local_options(lgr.default_threshold = "debug", lgr.default_config = NULL)
  withr::local_envvar(LGR_DEFAULT_CONFIG = NA)

  expect_identical(basic_config()$threshold, 500L)
  expect_identical(load_config()$threshold, 500L)
  expect_identical(lgr$config(NULL)$threshold, 500L)
  expect_identical(lgr$config(list(propagate = TRUE))$threshold, 500L)

  expect_identical(basic_config(threshold = "warn")$threshold, 300L)
  expect_identical(lgr$config(list(threshold = "warn"))$threshold, 300L)

  expect_identical(load_config(root_config())$threshold, 400L)
  expect_identical(
    load_config(list(loggers = list(a = list(appenders = list()))))$threshold, 400L
  )
  expect_identical(load_config(root_config(threshold = "warn"))$threshold, 300L)
})


test_that("the default threshold accepts names, numbers, off and all", {
  withr::local_envvar(LGR_DEFAULT_THRESHOLD = NA)
  for (x in list("debug", "DEBUG", "500", 500, 500L)) {
    withr::local_options(lgr.default_threshold = x)
    expect_identical(expect_no_warning(get_default_threshold()), 500L)
  }
  withr::local_options(lgr.default_threshold = "off")
  expect_identical(get_default_threshold(), 0L)
  withr::local_options(lgr.default_threshold = "all")
  expect_identical(get_default_threshold(), NA_integer_)
})


test_that("invalid default thresholds are treated as not set", {
  withr::local_envvar(LGR_DEFAULT_THRESHOLD = NA)
  withr::local_options(lgr.default_threshold = "loud")
  expect_warning(expect_identical(get_default_threshold(), 400L), "lgr.default_threshold.*loud")

  withr::local_envvar(LGR_DEFAULT_THRESHOLD = "debug")
  expect_warning(expect_identical(get_default_threshold(), 500L), "lgr.default_threshold")
})


# loading lgr -------------------------------------------------------------------

# These need an installed version of lgr, because the behaviour while a namespace
# is being loaded is tested. That is the case in `R CMD check`.
run_r <- function(code, env = character(), libpath = .libPaths()) {
  # not with `R_LIBS`, because the startup profile that callr sets for `devtools::check()`
  # is inherited by this process and overrides it with `.libPaths()`
  set_libpath <- paste0(".libPaths(", paste(deparse(libpath), collapse = ""), ")")
  script <- withr::local_tempfile(lines = c(set_libpath, code), fileext = ".R")
  withr::local_envvar(c(
    LGR_DEFAULT_CONFIG = NA, LGR_DEFAULT_THRESHOLD = NA, LGR_SUSPEND_LOGGING = NA, R_TESTS = NA
  ))
  withr::local_envvar(env)
  rscript <- file.path(R.home("bin"), "Rscript")
  suppressWarnings(system2(rscript, c("--no-init-file", shQuote(script)), stdout = TRUE, stderr = TRUE))
}


skip_if_not_installed_lgr <- function() {
  skip_on_cran()
  path <- getNamespaceInfo("lgr", "path")
  skip_if_not(file.exists(file.path(path, "Meta", "package.rds")), "lgr is not installed")
  dirname(path)
}


test_that("the default threshold is used when lgr is loaded", {
  lib <- c(skip_if_not_installed_lgr(), .libPaths())
  state <- "cat('threshold', lgr::lgr$threshold, names(lgr::lgr$appenders))"

  for (x in c("debug", "DEBUG", "500")) {
    expect_identical(run_r(state, c(LGR_DEFAULT_THRESHOLD = x), lib), "threshold 500 console")
  }

  res <- run_r(state, c(LGR_DEFAULT_THRESHOLD = "loud"), lib)
  expect_match(res, "LGR_DEFAULT_THRESHOLD.*loud", all = FALSE)
  expect_match(res, "threshold 400 console", all = FALSE)

  res <- run_r(c("options(lgr.default_threshold = 'loud')", state), libpath = lib)
  expect_match(res, "lgr.default_threshold.*loud", all = FALSE)
  expect_match(res, "threshold 400 console", all = FALSE)
})


test_that("the default config is not read when lgr is loaded", {
  lib <- c(skip_if_not_installed_lgr(), .libPaths())
  state <- "cat('threshold', lgr::lgr$threshold, names(lgr::lgr$appenders))"
  valid <- local_config_file("loggers: {root: {threshold: warn, appenders: []}}")

  for (x in c(valid, "nofile.yaml")) {
    expect_identical(run_r(state, c(LGR_DEFAULT_CONFIG = x), lib), "threshold 400 console")
  }
})


test_that("a default config can use a package that imports lgr", {
  skip_if_not_installed("yaml")
  lib <- c(skip_if_not_installed_lgr(), .libPaths())

  # a minimal stand-in for lgrExtra
  dir <- withr::local_tempdir()
  pkg <- file.path(dir, "lgrTestExt")
  testlib <- file.path(dir, "lib")
  dir.create(file.path(pkg, "R"), recursive = TRUE)
  dir.create(testlib)
  writeLines(c(
    "Package: lgrTestExt", "Version: 0.0.1", "Title: Test", "Description: Test.",
    "License: MIT", "Author: Test", "Maintainer: Test <test@example.com>", "Imports: lgr, R6"
  ), file.path(pkg, "DESCRIPTION"))
  writeLines(c("import(lgr)", "export(AppenderTest)"), file.path(pkg, "NAMESPACE"))
  writeLines(
    "AppenderTest <- R6::R6Class('AppenderTest', inherit = lgr::AppenderBuffer, cloneable = FALSE)",
    file.path(pkg, "R", "a.R")
  )
  withr::with_envvar(c(R_LIBS = paste(lib, collapse = .Platform$path.sep), R_TESTS = NA), {
    out <- system2(
      file.path(R.home("bin"), "R"),
      c("CMD", "INSTALL", "--no-test-load", paste0("--library=", shQuote(testlib)), shQuote(pkg)),
      stdout = TRUE, stderr = TRUE
    )
  })
  skip_if_not(dir.exists(file.path(testlib, "lgrTestExt")), "test package cannot be installed")

  cfg <- local_config_file("loggers: {root: {appenders: {ext: {class: 'lgrTestExt::AppenderTest'}}}}")
  res <- run_r(
    "lgr::load_config(); cat(class(lgr::lgr$appenders$ext)[[1]])",
    c(LGR_DEFAULT_CONFIG = cfg), c(testlib, lib)
  )
  expect_identical(res, "AppenderTest")
})


# bundled configs ---------------------------------------------------------------

test_that("advanced.yaml injects system info into events of all loggers", {
  local_clean_loggers()
  withr::local_envvar(METRICS_ENABLED = NA, APP_ENVIRONMENT = "test")
  load_config(system.file("configs", "advanced.yaml", package = "lgr"))

  lg <- get_logger("some/child")
  capture.output(lg$info("hello"))
  expect_identical(lg$last_event$environment, "test")
  expect_true(nzchar(lg$last_event$hostName))
})


test_that("all example configs are valid", {
  skip_if_not_installed("yaml")
  files <- list.files(system.file("configs", package = "lgr"), full.names = TRUE)
  expect_setequal(basename(files), c("minimal.yaml", "production.yaml", "advanced.yaml"))

  for (f in files) {
    expect_no_warning(expect_true(validate_config(f)))
    expect_match(readLines(f, n = 1), "^# ", info = f)
  }
})


test_that("production configs work in an empty directory", {
  skip_if_not_installed("jsonlite")
  local_clean_loggers()
  withr::local_envvar(LOG_FILE = NA, LOG_LEVEL = NA)
  withr::local_dir(withr::local_tempdir())
  load_config(system.file("configs", "production.yaml", package = "lgr"))

  console <- capture.output({
    for (lg in list(lgr, get_logger("other"), get_logger("noisypkg"))) {
      lg$error("error")
      lg$info("info")
      lg$debug("debug")
    }
  })
  expect_length(console, 5)

  events <- read_json_lines("application.jsonl")
  expect_identical(events$logger, c("root", "root", "other", "other", "noisypkg"))
  expect_equal(events$level, c(200, 400, 200, 400, 200))
})


test_that("production.yaml can be changed with environment variables", {
  skip_if_not_installed("jsonlite")
  local_clean_loggers()
  file <- withr::local_tempfile(fileext = ".jsonl")
  withr::local_envvar(LOG_FILE = file, LOG_LEVEL = "debug")
  withr::local_dir(withr::local_tempdir())
  load_config(system.file("configs", "production.yaml", package = "lgr"))

  capture.output(get_logger("other")$debug("hello"))
  expect_equal(read_json_lines(file)$level, 500)
  expect_false(file.exists("application.jsonl"))
})


test_that("JSON config files work in an empty directory", {
  skip_if_not_installed("jsonlite")
  cfg <- normalizePath(rprojroot::find_testthat_root_file("testdata", "config_production.json"))
  local_clean_loggers()
  withr::local_envvar(LOG_FILE = NA)
  withr::local_dir(withr::local_tempdir())
  load_config(cfg)

  capture.output({
    lgr$info("one")
    get_logger("other")$info("two")
    get_logger("mypkg")$info("three")
  })
  expect_length(readLines("application.jsonl"), 3)
})
