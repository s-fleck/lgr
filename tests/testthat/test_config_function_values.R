test_that("ref: resolves a function value on an arbitrary layout argument", {
  # use a real exported lgr function purely as a resolvable single-argument
  # function -- `ref:` is meant to look up functions from loaded packages
  # ("pkg::name"), not ad-hoc test-local closures
  cfg <- list(
    version = 1,
    layouts = list(
      custom = list(class = "LayoutJson", transform_event = list(ref = "lgr::default_exception_handler"))
    ),
    appenders = list(
      console = list(class = "AppenderConsole", layout = "custom")
    ),
    loggers = list(root = list(threshold = "info", appenders = "console"))
  )

  load_config(cfg)

  expect_identical(lgr$appenders[[1]]$layout$transform_event, default_exception_handler)

  lgr$config(NULL)
})


test_that("non-scalar ref is rejected", {
  cfg <- list(
    version = 1,
    layouts = list(
      dyn = list(class = "LayoutJson", transform_event = list(ref = c("a", "b")))
    ),
    appenders = list(console = list(class = "AppenderConsole", layout = "dyn")),
    loggers = list(root = list(appenders = "console"))
  )

  expect_error(load_config(cfg), "ref")
})


test_that("a bare string argument stays a literal, even if it matches a loaded function's name", {
  # `mean` is a loaded base R function; a `fmt` argument that happens to be
  # the literal string "mean" must not be silently resolved to the function
  cfg <- list(
    version = 1,
    layouts = list(fmt = list(class = "LayoutFormat", fmt = "mean")),
    appenders = list(console = list(class = "AppenderConsole", layout = "fmt")),
    loggers = list(root = list(threshold = "info", appenders = "console"))
  )

  load_config(cfg)

  expect_identical(lgr$appenders[[1]]$layout$fmt, "mean")

  lgr$config(NULL)
})
