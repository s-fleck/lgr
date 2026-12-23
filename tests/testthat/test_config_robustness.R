# packages --------------------------------------------------------------------

test_that("the reason why a package cannot be loaded is reported", {
  expect_error(get0_R6Class("notAPackage123::Foo"), "required for constructor.*could not be loaded")
  expect_error(get0_function("notAPackage123::foo"), "required for function.*could not be loaded")
})


# parsing ---------------------------------------------------------------------

test_that("empty YAML keys are treated like missing ones", {
  withr::defer(lgr$config(NULL))
  cfg <- "filters:\nloggers:\n  root:\n    appenders:\n    threshold: warn\n  robust/empty:\n"

  expect_no_error(load_config(cfg))
  expect_identical(lgr$threshold, 300L)
  expect_length(lgr$appenders, 0)

  expect_no_error(load_config(
    "appenders:\n  con:\n    class: AppenderConsole\n    layout:\n    filters:\nloggers:\n  root:\n    appenders: con\n"
  ))
})


test_that("JSON arrays behave like YAML sequences", {
  skip_if_not_installed("jsonlite")
  json <- '{"layouts": {"l": {"class": "LayoutJson", "excluded_fields": ["rawMsg", "caller"]}}, "loggers": {"root": {"appenders": []}}}'
  yaml <- "layouts:\n  l:\n    class: LayoutJson\n    excluded_fields: [rawMsg, caller]\nloggers: {root: {appenders: []}}\n"

  expect_identical(prepare_config(json)$layouts, prepare_config(yaml)$layouts)
  expect_no_error(resolve_config(prepare_config(json)))
})


test_that("a missing config file is reported as such", {
  expect_error(prepare_config("nofile.yaml"), "'nofile.yaml' does not exist")
  expect_error(prepare_config("C:\\some\\dir\\nofile.yaml"), "does not exist")
  expect_no_error(suppressWarnings(prepare_config("version: 1")))
})


# interpolation ---------------------------------------------------------------

test_that("substituted values are not interpolated again", {
  withr::local_envvar(LOOPVAR = "${LOOPVAR}", PW = "a${abc}\\1b", LGR_X = "x")
  expect_identical(interpolate_string("${LOOPVAR}"), "${LOOPVAR}")
  expect_identical(interpolate_string("pw=${PW}"), "pw=a${abc}\\1b")
  expect_identical(interpolate_string("${LGR_X}-$${LGR_X}-${LGR_UNSET:-d}"), "x-${LGR_X}-d")
})


test_that("number-like values are only converted if nothing is lost", {
  for (x in c("2026.10", "0012", "12345678901234567890", "1.0")) {
    expect_identical(coerce_interpolated(x), x)
  }
  expect_identical(coerce_interpolated("1048576"), 1048576)
  expect_identical(coerce_interpolated("100000"), 100000)
  expect_identical(coerce_interpolated("-0.25"), -0.25)
})


# functions -------------------------------------------------------------------

test_that("list configs may contain functions", {
  withr::defer(lgr$config(NULL))
  handler <- function(e) NULL
  filter <- function(event) TRUE

  load_config(list(loggers = list(root = list(
    exception_handler = handler,
    filters = list(filter),
    appenders = list()
  ))))
  expect_identical(lgr$exception_handler, handler)
  expect_identical(lgr$filters[[1]], filter)
})


# names and atomicity ---------------------------------------------------------

test_that("appenders and filters keep their names", {
  withr::defer(lgr$config(NULL))
  load_config(list(
    filters = list(f = list(class = "FilterForceLevel", level = "info")),
    loggers = list(root = list(
      appenders = list(console = list(class = "AppenderConsole"), buffer = list(class = "AppenderBuffer")),
      filters = "f"
    ))
  ))

  expect_named(lgr$appenders, c("console", "buffer"))
  expect_named(lgr$filters, "f")
  lgr$remove_filter("f")
  expect_length(lgr$filters, 0)
})


test_that("invalid filters and appenders fail before any logger is changed", {
  withr::defer({
    lgr$config(NULL)
    get_logger("aaa", reset = TRUE)
  })
  lg <- get_logger("aaa")$set_threshold("fatal")

  expect_error(
    load_config(list(loggers = list(
      aaa = list(threshold = "trace"),
      root = list(appenders = list(), filters = list(list(ref = "base::identity")))
    ))),
    "event"
  )
  expect_error(
    load_config(list(loggers = list(
      aaa = list(threshold = "trace"),
      root = list(appenders = list(list(class = "LayoutFormat")))
    ))),
    "must be Appenders"
  )
  expect_identical(lg$threshold, 100L)
})


# bundled files ---------------------------------------------------------------

test_that("advanced.yaml logs metrics when they are enabled", {
  skip_if_not_installed("jsonlite")
  withr::defer(lgr$config(NULL))
  config <- normalizePath(system.file("configs", "advanced.yaml", package = "lgr"))
  withr::local_dir(withr::local_tempdir())
  withr::local_envvar(METRICS_ENABLED = "true")
  dir.create("logs")

  load_config(config)
  capture.output(lgr$info("hello"))
  res <- jsonlite::fromJSON(readLines("logs/metrics.jsonl"))
  expect_identical(res$msg, "hello")
  expect_type(res$timestamp, "double")
})


# plain lists -----------------------------------------------------------------

test_that("a plain list resets the settings that it does not contain", {
  withr::defer({
    lgr$config(NULL)
    get_logger("robust/plain", reset = TRUE)
  })
  lg <- get_logger("robust/plain")
  lg$config(list(
    threshold = "error",
    appenders = AppenderBuffer$new(),
    filters = list(function(event) TRUE),
    propagate = FALSE
  ))

  lg$config(list(threshold = "warn"))
  expect_identical(lg$threshold, 300L)
  expect_length(lg$appenders, 0)
  expect_length(lg$filters, 0)
  expect_true(lg$propagate)

  lgr$set_threshold("fatal")
  expect_no_warning(lgr$config(list(appenders = AppenderBuffer$new())))
  expect_identical(lgr$threshold, as.integer(getOption("lgr.default_threshold", 400L)))
})


test_that("an invalid plain list does not change the logger", {
  withr::defer(get_logger("robust/plain", reset = TRUE))
  lg <- get_logger("robust/plain")$set_threshold("error")

  expect_error(lg$config(list(threshold = "warn", appenders = "foo")), "Appender")
  expect_error(lg$config(list(AppenderBuffer$new())), "must be named")
  expect_identical(lg$threshold, 200L)
})
