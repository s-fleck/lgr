local_reset_loggers <- function(env = parent.frame()) {
  reset <- function() {
    get_logger("regr/plain", reset = TRUE)
    lgr$config(NULL)
  }
  reset()
  withr::defer(reset(), envir = env)
}


local_global <- function(..., env = parent.frame()) {
  objs <- list(...)
  list2env(objs, globalenv())
  withr::defer(rm(list = names(objs), envir = globalenv()), envir = env)
}


root_with <- function(...) {
  list(loggers = list(root = list(...)))
}


test_that("a filter can be named `filter`", {
  local_reset_loggers()
  local_global(
    lgr_test_keep = function(event) TRUE,
    lgr_test_drop = function(event) FALSE
  )
  load_config(root_with(
    appenders = list(class = "AppenderBuffer"),
    filters = list(filter = list(ref = "lgr_test_keep"), drop = list(ref = "lgr_test_drop"))
  ))
  expect_named(lgr$filters, c("filter", "drop"))
  lgr$info("secret")
  expect_length(lgr$appenders[[1]]$buffer_events, 0)
})


test_that("function references can be nested in arguments", {
  skip_if_not_installed("yaml")
  local_reset_loggers()
  cfg <- "loggers: {root: {appenders: {c: {class: AppenderConsole,
    layout: {class: LayoutFormat, fmt: '%L %m', colors: {info: {ref: %s}}}}}}}"

  load_config(sub("%s", "toupper", cfg, fixed = TRUE))
  expect_identical(lgr$appenders$c$layout$colors$info, toupper)
  expect_output(expect_no_warning(lgr$info("hello")), "INFO")

  expect_error(load_config(sub("%s", "nope_fun", cfg, fixed = TRUE)), "nope_fun.*layout\\.colors\\.info")
  expect_error(
    validate_config(sub("%s", "[a, b]", cfg, fixed = TRUE)),
    "layout.colors.info.ref", fixed = TRUE
  )
})


test_that("internal functions of lgr do not mask functions of the user", {
  local_reset_loggers()
  handler <- function(e) NULL
  local_global(walk = handler)
  load_config(root_with(appenders = list(class = "AppenderBuffer"), exception_handler = "walk"))
  expect_identical(lgr$exception_handler, handler)

  expect_null(get0_function("standardize_filters_list"))
  expect_identical(get0_function("default_exception_handler"), default_exception_handler)
})


test_that("only thresholds of loggers and appenders are normalized", {
  local_reset_loggers()
  load_config(list(
    appenders = list(
      inner = list(class = "AppenderBuffer", threshold = "WARN"),
      outer = list(class = "AppenderBuffer", flush_threshold = FALSE, appenders = list(
        list(class = "AppenderBuffer", threshold = FALSE)
      ))
    ),
    loggers = list(root = list(
      threshold = "DEBUG",
      appenders = c("inner", "outer"),
      filters = list(list(class = "FilterInject", threshold = FALSE, flush_threshold = "INFO"))
    ))
  ))
  expect_identical(lgr$threshold, 500L)
  expect_identical(lgr$appenders$inner$threshold, 300L)
  expect_identical(lgr$appenders$outer$appenders[[1]]$threshold, 0L)

  lgr$info("foo")
  expect_false(lgr$last_event$threshold)
  expect_identical(lgr$last_event$flush_threshold, "INFO")
})


test_that("YAML strings in flow style are not mistaken for JSON", {
  skip_if_not_installed("yaml")
  skip_if_not_installed("jsonlite")
  local_reset_loggers()
  load_config("{loggers: {root: {threshold: warn, appenders: {class: AppenderBuffer}}}}")
  expect_identical(lgr$threshold, 300L)

  # the message of the JSON parser is kept if the text is neither
  expect_error(load_config("{\"loggers\": {\"root\": }"), "parse error")
})


test_that("empty values of appender and layout arguments are accepted", {
  skip_if_not_installed("yaml")
  skip_if_not_installed("jsonlite")
  local_reset_loggers()
  cfg <- "
loggers:
  root:
    appenders:
      c:
        class: AppenderConsole
        threshold:
        layout: {class: LayoutJson, excluded_fields: []}"
  expect_true(validate_config(cfg))
  load_config(cfg)
  expect_identical(lgr$appenders$c$threshold, NA_integer_)
  expect_output(lgr$info("hi"), "\"rawMsg\"", fixed = TRUE)
})


test_that("Logger$config() does not change the logger if a setting is invalid", {
  local_reset_loggers()
  lg <- get_logger("regr/plain")$set_threshold("warn")$add_appender(AppenderBuffer$new(), "b")

  expect_error(lg$config(list(propagate = "yes")))
  expect_error(lg$config(list(exception_handler = "foo")))
  expect_identical(lg$threshold, 300L)
  expect_named(lg$appenders, "b")

  # `NULL` is the same as a missing setting
  lg$config(list(threshold = "error", exception_handler = NULL, propagate = NULL))
  expect_identical(lg$threshold, 200L)
  expect_true(lg$propagate)
  expect_identical(lg$exception_handler, default_exception_handler)
})
