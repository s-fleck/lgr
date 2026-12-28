test_that("default fields are present", {
  f <- FilterInjectSystemInfo$new()

  expect_true(nzchar(f$values[["hostName"]]))
  expect_true(nzchar(f$values[["rVersion"]]))
})


test_that("containerId is present only when running in a Docker container", {
  local_mocked_bindings(is_in_docker_container = function() TRUE, .package = "lgr")
  f <- FilterInjectSystemInfo$new()
  expect_true("containerId" %in% names(f$values))
  expect_true(nzchar(f$values[["containerId"]]))

  local_mocked_bindings(is_in_docker_container = function() FALSE, .package = "lgr")
  f2 <- FilterInjectSystemInfo$new()
  expect_false("containerId" %in% names(f2$values))
})


test_that("scriptFile is omitted (not erroring) when it cannot be determined", {
  local_mocked_bindings(get_current_scriptfile = function() NULL, .package = "lgr")
  f <- FilterInjectSystemInfo$new()
  expect_false("scriptFile" %in% names(f$values))
})


test_that("an explicit value overrides a computed default", {
  f <- FilterInjectSystemInfo$new(hostName = "custom-host")
  expect_identical(f$values[["hostName"]], "custom-host")
  # other computed defaults are still present
  expect_true(nzchar(f$values[["rVersion"]]))
})


test_that("extra custom values are injected alongside the computed bundle", {
  f <- FilterInjectSystemInfo$new(environment = "prod", "service.name" = "myApp")
  expect_identical(f$values[["environment"]], "prod")
  expect_identical(f$values[["service.name"]], "myApp")
  expect_true(nzchar(f$values[["hostName"]]))
})


test_that("scriptFile detection degrades gracefully when rstudioapi reports unavailable", {
  skip_if_not_installed("rstudioapi")
  local_mocked_bindings(isAvailable = function(...) FALSE, .package = "rstudioapi")
  expect_null(get_current_scriptfile_rstudio())
  # the whole bundle still constructs fine, falling through to other detection methods
  expect_no_error(FilterInjectSystemInfo$new())
})


test_that("source() detection copes with function objects on the call stack", {
  # do.call() with a function object is how the config loader calls constructors
  expect_no_error(do.call(function() get_current_scriptfile_source(), list()))
})


test_that("source() detection finds the sourced file", {
  path <- withr::local_tempfile(fileext = ".R")
  writeLines("res <- get_current_scriptfile_source()", path)

  # the path is passed as a variable, not as a literal
  env <- new.env(parent = environment(get_current_scriptfile_source))
  source(path, local = env)
  expect_identical(env$res, normalizePath(path))

  env$res <- NULL
  base::source(path, local = env)
  expect_identical(env$res, normalizePath(path))

  # relative path with chdir = TRUE
  env$res <- NULL
  withr::local_dir(dirname(dirname(path)))
  source(
    file.path(basename(dirname(path)), basename(path)),
    local = env,
    chdir = TRUE
  )
  expect_identical(env$res, normalizePath(path))
})


test_that("FilterInjectSystemInfo actually injects values into log events", {
  lg <- get_logger("test/system_info")
  lg$set_propagate(FALSE)
  lg$add_appender(AppenderBuffer$new(), "buf")
  lg$add_filter(FilterInjectSystemInfo$new(environment = "test"), "systemInfo")

  lg$info("hello")
  event <- lg$appenders$buf$buffer_events[[1]]

  expect_identical(event$values[["environment"]], "test")
  expect_true(nzchar(event$values[["hostName"]]))

  lg$config(NULL)
})


test_that("FilterInjectSystemInfo is usable from a declarative config with no loader changes", {
  cfg <- list(
    version = 1,
    filters = list(systemInfo = list(class = "FilterInjectSystemInfo", environment = "prod")),
    appenders = list(console = list(class = "AppenderConsole")),
    loggers = list(root = list(threshold = "info", appenders = "console", filters = "systemInfo"))
  )

  load_config(cfg)

  expect_length(lgr$filters, 1)
  expect_true(inherits(lgr$filters[[1]], "FilterInjectSystemInfo"))
  expect_identical(lgr$filters[[1]]$values[["environment"]], "prod")
  expect_true(nzchar(lgr$filters[[1]]$values[["hostName"]]))

  lgr$config(NULL)
})


test_that("the active RStudio document is only used as last resort", {
  local_mocked_bindings(
    get_current_scriptfile_r = function() NULL,
    get_current_scriptfile_rscript = function() NULL,
    get_current_scriptfile_source = function() "sourced.R",
    get_current_scriptfile_rstudio = function() "open.R",
    .package = "lgr"
  )
  expect_identical(get_current_scriptfile(), "sourced.R")

  local_mocked_bindings(get_current_scriptfile_source = function() NULL, .package = "lgr")
  expect_identical(get_current_scriptfile(), "open.R")
})


test_that("spaces in script paths are decoded", {
  for (exe in c("R", "Rscript")) {
    local_mocked_bindings(
      commandArgs = function(trailingOnly = FALSE) {
        if (trailingOnly) character(0) else c(exe, "--no-echo", "--file=my~+~script.R")
      },
      .package = "base"
    )
    f <- if (exe == "R") get_current_scriptfile_r else get_current_scriptfile_rscript
    expect_identical(f(), "my script.R")
  }
})
