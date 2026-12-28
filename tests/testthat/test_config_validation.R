local_reset_root <- function(env = parent.frame()) {
  withr::defer(lgr$config(NULL), envir = env)
}


# a config with a single appender, which is attached to the root logger
appender_config <- function(...) {
  list(appenders = list(con = list(...)), loggers = list(root = list(appenders = "con")))
}


local_global <- function(..., env = parent.frame()) {
  objects <- list(...)
  list2env(objects, globalenv())
  withr::defer(rm(list = names(objects), envir = globalenv()), envir = env)
}


# lookup ------------------------------------------------------------------------

test_that("classes without a package are not looked up in other packages", {
  # `testthat` is loaded and attached
  expect_true(R6::is.R6Class(get0_R6Class("testthat::CheckReporter")))
  expect_null(get0_R6Class("CheckReporter"))

  expect_error(
    validate_config(appender_config(class = "CheckReporter")),
    "appenders.con.class.*pkg::ClassName",
    class = "ConfigValidationError"
  )
})


test_that("functions without a package are not looked up in other packages", {
  local_reset_root()
  expect_true("package:utils" %in% search())
  loadNamespace("withr")

  for (nm in c("head", "defer")) {
    expect_error(
      load_config(list(loggers = list(root = list(appenders = list(), filters = list(list(ref = nm)))))),
      paste0(nm, ".*loggers.root.filters\\[0\\]")
    )
  }
  expect_identical(get0_function("utils::head"), utils::head)
})


test_that("classes and functions are found in the global environment", {
  local_reset_root()
  filter <- function(event) TRUE
  local_global(
    AppenderLgrTest = R6::R6Class("AppenderLgrTest", inherit = AppenderBuffer, cloneable = FALSE),
    lgr_test_filter = filter
  )

  cfg <- appender_config(class = "AppenderLgrTest", filters = list(ref = "lgr_test_filter"))
  expect_true(validate_config(cfg))
  load_config(cfg)
  expect_s3_class(lgr$appenders$con, "AppenderLgrTest")
  expect_identical(lgr$appenders$con$filters[[1]], filter)
})


test_that("lgr and base R take precedence over the global environment", {
  local_global(AppenderConsole = AppenderBuffer, as.numeric = function(x) "wrong")
  expect_identical(get0_R6Class("AppenderConsole"), lgr::AppenderConsole)
  expect_identical(get0_function("as.numeric"), base::as.numeric)
})


test_that("functions of base R are found", {
  local_reset_root()
  load_config(appender_config(
    class = "AppenderConsole",
    layout = list(class = "LayoutJson", timestamp_fmt = list(ref = "as.numeric"))
  ))
  expect_identical(lgr$appenders$con$layout$timestamp_fmt, base::as.numeric)
})


test_that("malformed names do not exist", {
  for (x in c("", "::", "a::", "AppenderConsole::", "::AppenderConsole", "lgr:::AppenderConsole", "a::b::c")) {
    expect_null(get0_R6Class(x), info = x)
    expect_null(get0_function(x), info = x)
  }
})


# paths of missing variables ------------------------------------------------------

test_that("errors about missing variables contain the config path", {
  withr::local_envvar(LGR_T_UNSET = NA)
  expect_missing <- function(text, path) {
    err <- expect_error(validate_config(text), "LGR_T_UNSET", class = "ConfigInterpolationError")
    expect_match(conditionMessage(err), paste0("[", path, "]"), fixed = TRUE)
  }

  expect_missing(
    "appenders:\n  logfile: {class: AppenderFile, file: '${LGR_T_UNSET}'}\n",
    "appenders.logfile.file"
  )
  expect_missing("loggers:\n  root: {threshold: '${LGR_T_UNSET}'}\n", "loggers.root.threshold")
  expect_missing("loggers:\n  root: {appenders: [a, '${LGR_T_UNSET}']}\n", "loggers.root.appenders[1]")
  expect_missing(
    "loggers:\n  app:\n    appenders:\n      - con\n      - {class: AppenderFile, file: '${LGR_T_UNSET}'}\n",
    "loggers.app.appenders[1].file"
  )
  expect_missing(
    "appenders:\n  a: {class: AppenderConsole, enabled: '${LGR_T_UNSET}'}\n",
    "appenders.a.enabled"
  )

  file <- withr::local_tempfile(
    lines = "loggers: {root: {threshold: '${LGR_T_UNSET}'}}", fileext = ".yaml"
  )
  err <- expect_error(load_config(file), "[loggers.root.threshold]", fixed = TRUE)
  expect_match(conditionMessage(err), basename(file), fixed = TRUE)
})


# classes -------------------------------------------------------------------------

test_that("classes that do not exist are rejected", {
  expect_error(
    validate_config(appender_config(class = "AppenderConsle")),
    "[appenders.con.class]", fixed = TRUE, class = "ConfigValidationError"
  )
  expect_error(
    validate_config(appender_config(class = "lgr::AppenderNope")),
    "[appenders.con.class]", fixed = TRUE, class = "ConfigValidationError"
  )
  # a function is not a class
  expect_error(validate_config(appender_config(class = "basic_config")), "does not exist")
  expect_true(validate_config(appender_config(class = "AppenderConsle", enabled = FALSE)))
})


test_that("validation does not create files", {
  file <- withr::local_tempfile()
  expect_true(validate_config(appender_config(class = "AppenderFile", file = file)))
  expect_false(file.exists(file))
})


# arguments -----------------------------------------------------------------------

test_that("unknown arguments are rejected with a suggestion", {
  expect_error(
    validate_config(appender_config(class = "AppenderConsole", treshold = "info")),
    "\\[appenders.con.treshold\\].*Did you mean 'threshold'",
    class = "ConfigValidationError"
  )
})


test_that("errors about unknown arguments do not contain the value", {
  withr::local_envvar(LGR_T_TOKEN = "s3cr3t")
  cfg <- appender_config(class = "AppenderConsole", tokn = "${LGR_T_TOKEN}")

  for (f in list(validate_config, load_config)) {
    err <- expect_error(f(cfg), "appenders.con.tokn", fixed = TRUE)
    expect_no_match(conditionMessage(err), "s3cr3t")
  }
})


test_that("arguments of inherited constructors are accepted", {
  local_global(
    AppenderLgrTest = R6::R6Class("AppenderLgrTest", inherit = AppenderBuffer, cloneable = FALSE)
  )
  expect_true(validate_config(appender_config(class = "AppenderLgrTest", buffer_size = 10)))
  expect_error(
    validate_config(appender_config(class = "AppenderLgrTest", bufer_size = 10)),
    "Did you mean 'buffer_size'"
  )
})


test_that("classes without a constructor accept no arguments", {
  local_global(LayoutLgrTest = R6::R6Class("LayoutLgrTest", cloneable = FALSE))
  layout_config <- function(...) list(layouts = list(l = list(class = "LayoutLgrTest", ...)),
                                      loggers = list(root = list(appenders = list())))
  expect_true(validate_config(layout_config()))
  expect_error(validate_config(layout_config(fmt = "%m")), "[layouts.l.fmt]", fixed = TRUE)
})


test_that("constructors with ... accept any argument", {
  expect_true(validate_config(list(
    filters = list(f = list(class = "FilterInject", app = "myapp")),
    loggers = list(root = list(appenders = list(), filters = "f"))
  )))
})


test_that("all bundled configs are valid", {
  files <- list.files(system.file("configs", package = "lgr"), full.names = TRUE)
  expect_gt(length(files), 0)
  for (file in files) {
    expect_true(validate_config(file), info = file)
  }
})


# unavailable packages --------------------------------------------------------------

test_that("classes of unavailable packages lead to a warning", {
  cfg <- appender_config(class = "notAPackage123::AppenderX", foo = 1)

  warnings <- capture_warnings(res <- validate_config(cfg))
  expect_true(res)
  expect_length(warnings, 1)
  expect_match(warnings, "notAPackage123")

  # the rest of the config is still checked
  cfg$loggers$root$threshold <- "loud"
  expect_warning(
    expect_error(validate_config(cfg), "loggers.root.threshold"),
    "notAPackage123"
  )

  cfg <- appender_config(class = "notAPackage123::AppenderX", enabled = FALSE)
  expect_no_warning(expect_true(validate_config(cfg)))
})


test_that("load_config() fails without a warning if a package is not available", {
  expect_no_warning(expect_error(
    load_config(appender_config(class = "notAPackage123::AppenderX")),
    "\\[appenders.con\\].*notAPackage123"
  ))
})


# thresholds ------------------------------------------------------------------------

test_that("thresholds are accepted in any case", {
  local_reset_root()
  withr::local_envvar(LOG_LEVEL = "DEBUG")
  load_config("
appenders:
  buf: {class: AppenderBuffer, threshold: Warn, flush_threshold: Error}
loggers:
  root:
    threshold: ${LOG_LEVEL:-info}
    appenders: buf
")
  expect_identical(lgr$threshold, 500L)
  expect_identical(lgr$appenders$buf$threshold, 300L)
  expect_identical(lgr$appenders$buf$flush_threshold, 200L)

  thresholds <- c(OFF = 0L, All = NA, debug = 500L)
  for (x in names(thresholds)) {
    withr::local_envvar(LOG_LEVEL = x)
    load_config("loggers: {root: {threshold: '${LOG_LEVEL}', appenders: []}}\n")
    expect_identical(lgr$threshold, thresholds[[x]], info = x)
  }
})


test_that("unknown thresholds are shown as they were written", {
  expect_error(
    validate_config("loggers: {root: {threshold: LOUD}}\n"),
    "\\[loggers.root.threshold\\].*LOUD"
  )
})


test_that("custom levels may contain uppercase letters", {
  local_reset_root()
  withr::local_options(lgr.log_levels = c(getOption("lgr.log_levels"), Audit = 250L))
  load_config("loggers: {root: {threshold: Audit, appenders: []}}\n")
  expect_identical(lgr$threshold, 250L)
})


# root logger and empty configs -------------------------------------------------------

test_that("a misspelled root logger is rejected", {
  for (nm in c("Root", "ROOT")) {
    expect_error(
      validate_config(sprintf("loggers: {%s: {threshold: warn}}\n", nm)),
      sprintf("\\[loggers.%s\\].*Did you mean 'root'", nm),
      class = "ConfigValidationError"
    )
  }
})


test_that("empty configs are rejected", {
  local_reset_root()
  lgr$set_threshold("fatal")

  for (ext in c(".yaml", ".json", "")) {
    for (lines in list(character(0), c("", "  "))) {
      file <- withr::local_tempfile(lines = lines, fileext = ext)
      err <- expect_error(load_config(file), "config is empty", class = "ConfigValidationError")
      expect_match(conditionMessage(err), basename(file), fixed = TRUE)
    }
  }

  file <- withr::local_tempfile(lines = c("# loggers:", "#   root:"), fileext = ".yaml")
  expect_error(load_config(file), paste0(basename(file), ".*config is empty"))

  for (text in c("", "# comment", "# comment\n")) {
    expect_error(validate_config(text), "config is empty")
  }
  expect_identical(lgr$threshold, 100L)
})


# constructor errors --------------------------------------------------------------------

test_that("errors of constructors contain the path of the component", {
  load_error <- function(cfg) {
    err <- suppressWarnings(expect_error(load_config(cfg)))
    expect_null(conditionCall(err))
    conditionMessage(err)
  }

  bad_file <- list(class = "AppenderFile", file = file.path(tempdir(), "no", "such", "dir", "a.log"))
  original <- suppressWarnings(conditionMessage(expect_error(AppenderFile$new(bad_file$file))))

  expect_identical(
    load_error(list(appenders = list(logfile = bad_file))),
    paste("[appenders.logfile]", original)
  )
  expect_identical(
    load_error(list(loggers = list(app = list(appenders = list(list(class = "AppenderConsole"), bad_file))))),
    paste("[loggers.app.appenders[1]]", original)
  )

  # a nested component is only reported with its own path
  original <- conditionMessage(expect_error(LayoutFormat$new(fmt = 1)))
  expect_identical(
    load_error(list(appenders = list(con = list(
      class = "AppenderConsole", layout = list(class = "LayoutFormat", fmt = 1)
    )))),
    paste("[appenders.con.layout]", original)
  )
})


test_that("components of the wrong kind are reported with their path", {
  layout <- list(class = "LayoutFormat")
  expect_error(
    load_config(list(loggers = list(root = list(appenders = list(list(class = "AppenderConsole"), layout))))),
    "[loggers.root.appenders[1]] `appenders` must be Appenders", fixed = TRUE
  )
  expect_error(
    load_config(list(loggers = list(root = list(appenders = list(), filters = list(layout))))),
    "[loggers.root.filters[0]] `filters` must be EventFilters", fixed = TRUE
  )
})


# replaced appenders ----------------------------------------------------------------------

empty_config <- list(loggers = list(root = list(appenders = list())))


# an appender that counts how often it is flushed, and fails
AppenderFailing <- R6::R6Class(
  "AppenderFailing",
  inherit = AppenderBuffer,
  cloneable = FALSE,
  public = list(
    n_flushed = 0,
    flush = function() {
      self$n_flushed <- self$n_flushed + 1
      stop("destination is not available")
    }
  )
)


# prevent further flushes by the finalizer
new_failing_appender <- function(env = parent.frame()) {
  app <- AppenderFailing$new()
  withr::defer(app$set_flush_on_exit(FALSE), envir = env)
  app
}


test_that("buffers of replaced appenders are flushed", {
  local_reset_root()
  file <- withr::local_tempfile()
  sink <- list(class = "AppenderFile", file = file, layout = list(class = "LayoutFormat", fmt = "%m"))
  buffer <- function(...) list(class = "AppenderBuffer", ...)

  load_config(appender_config(class = "AppenderBuffer", appenders = list(sink)))
  lgr$info("one")
  expect_length(readLines(file), 0)
  load_config(empty_config)
  expect_identical(readLines(file), "one")

  # nested buffers
  load_config(appender_config(
    class = "AppenderBuffer", appenders = list(buffer(appenders = list(sink)))
  ))
  lgr$info("two")
  load_config(empty_config)
  expect_identical(readLines(file), c("one", "two"))

  load_config(appender_config(
    class = "AppenderBuffer", flush_on_exit = FALSE, appenders = list(sink)
  ))
  lgr$info("three")
  load_config(empty_config)
  expect_identical(readLines(file), c("one", "two"))
})


test_that("appenders of loggers that are not listed are flushed", {
  local_reset_root()
  withr::defer(get_logger("cfg/flush")$config(NULL))
  target <- AppenderBuffer$new()
  lg <- get_logger("cfg/flush")$set_propagate(FALSE)
  lg$add_appender(AppenderBuffer$new(appenders = target))
  lg$info("hello")

  load_config(empty_config)
  expect_length(target$buffer_events, 0)
  expect_length(lg$appenders, 0)
})


test_that("empty buffers are not flushed", {
  local_reset_root()
  app <- new_failing_appender()
  lgr$set_appenders(list(app))
  expect_no_warning(load_config(empty_config))
  expect_identical(app$n_flushed, 0)
})


test_that("a flush that fails is a warning", {
  local_reset_root()
  file <- withr::local_tempfile()
  sink <- AppenderFile$new(file, layout = LayoutFormat$new("%m"))
  app <- new_failing_appender()
  # inner appenders are flushed nevertheless
  inner <- AppenderBuffer$new(appenders = sink)
  app$set_appenders(list(inner))
  lgr$set_appenders(list(app, AppenderBuffer$new(appenders = sink)))
  lgr$info("outer")
  inner$append(lgr$last_event)

  expect_warning(
    load_config(list(loggers = list(root = list(threshold = "warn", appenders = list())))),
    "AppenderFailing.*destination is not available"
  )
  expect_identical(readLines(file), c("outer", "outer"))
  expect_identical(lgr$threshold, 300L)
  expect_length(lgr$appenders, 0)
})


test_that("a failed flush of a shared appender is not repeated", {
  local_reset_root()
  withr::defer(get_logger("cfg/shared")$config(NULL))
  app <- new_failing_appender()
  lgr$set_appenders(list(app))
  get_logger("cfg/shared")$set_appenders(list(app))
  lgr$info("hello")

  expect_length(capture_warnings(load_config(empty_config)), 1)
  expect_identical(app$n_flushed, 1)
})


test_that("a shared inner buffer is flushed after each outer one", {
  local_reset_root()
  file <- withr::local_tempfile()
  sink <- AppenderFile$new(file, layout = LayoutFormat$new("%m"))
  inner <- AppenderBuffer$new(appenders = sink)
  lgr$set_appenders(list(
    AppenderBuffer$new(appenders = inner), AppenderBuffer$new(appenders = inner)
  ))
  lgr$info("hello")

  load_config(empty_config)
  expect_identical(readLines(file), c("hello", "hello"))
})


test_that("buffers are not flushed if the config is invalid", {
  local_reset_root()
  target <- AppenderBuffer$new()
  app <- AppenderBuffer$new(appenders = target)
  lgr$set_appenders(list(app))
  lgr$info("hello")

  expect_error(load_config(list(loggers = list(root = list(foo = 1)))))
  expect_identical(lgr$appenders[[1]], app)
  expect_length(app$buffer_events, 1)
  expect_length(target$buffer_events, 0)
})


# conversion of variables --------------------------------------------------------------------

test_that("quoted references are converted, unless text is added", {
  withr::local_envvar(LGR_T_ID = "12345", LGR_T_ZERO = "0012")
  read_fmt <- function(x) {
    interpolate_config(read_config_source(paste0("layouts:\n  l: {class: LayoutFormat, fmt: ", x, "}\n")))$layouts$l$fmt
  }

  expect_identical(read_fmt('"${LGR_T_ID}"'), 12345)
  expect_identical(read_fmt('"${LGR_T_ZERO}"'), "0012")
  expect_identical(read_fmt('"./${LGR_T_ID}"'), "./12345")
  expect_identical(
    interpolate_config(list(fmt = Sys.getenv("LGR_T_ID")))$fmt, "12345"
  )
})
