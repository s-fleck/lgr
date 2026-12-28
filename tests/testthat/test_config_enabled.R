test_that("a disabled named appender is dropped from a referencing logger without error", {
  cfg <- list(
    version = 1,
    appenders = list(
      console = list(class = "AppenderConsole"),
      metrics = list(class = "AppenderConsole", enabled = FALSE)
    ),
    loggers = list(root = list(threshold = "info", appenders = c("console", "metrics")))
  )

  load_config(cfg)

  expect_length(lgr$appenders, 1)
  expect_true(inherits(lgr$appenders[[1]], "AppenderConsole"))

  lgr$config(NULL)
})


test_that("a disabled inline filter is dropped from a filters list", {
  cfg <- list(
    version = 1,
    appenders = list(console = list(class = "AppenderConsole")),
    loggers = list(root = list(
      threshold = "info",
      appenders = "console",
      filters = list(
        list(class = "FilterForceLevel", level = "warn"),
        list(class = "FilterForceLevel", level = "error", enabled = FALSE)
      )
    ))
  )

  load_config(cfg)

  expect_length(lgr$filters, 1)
  expect_identical(lgr$filters[[1]]$level, 300L)  # warn

  lgr$config(NULL)
})


test_that("enabled can be toggled via environment interpolation", {
  withr::local_envvar(c(METRICS_ENABLED = NA))

  cfg <- list(
    version = 1,
    appenders = list(metrics = list(class = "AppenderConsole", enabled = "${METRICS_ENABLED:-false}")),
    loggers = list(root = list(threshold = "info", appenders = "metrics"))
  )

  load_config(cfg)
  expect_length(lgr$appenders, 0)
  lgr$config(NULL)

  withr::local_envvar(c(METRICS_ENABLED = "true"))
  load_config(cfg)
  expect_length(lgr$appenders, 1)
  lgr$config(NULL)
})


test_that("a non-boolean enabled value is rejected", {
  cfg <- list(
    version = 1,
    appenders = list(console = list(class = "AppenderConsole", enabled = "sure")),
    loggers = list(root = list(appenders = "console"))
  )

  expect_error(load_config(cfg), "boolean")
})


test_that("enabled is not forwarded as a constructor argument", {
  cfg <- list(
    version = 1,
    appenders = list(console = list(class = "AppenderConsole", enabled = TRUE)),
    loggers = list(root = list(threshold = "info", appenders = "console"))
  )

  # would error if `enabled` were passed on to AppenderConsole$new(...)
  expect_silent(load_config(cfg))
  expect_length(lgr$appenders, 1)

  lgr$config(NULL)
})
