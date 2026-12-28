# Functions in configs: given by name with `ref:`, or directly if the config is a
# list. Inline R code is not supported.
#
# Run interactively, one section at a time.

library(lgr)

# --- 1. ref: looks up a function by name --------------------------------------
cat("\n--- ref ---\n")
no_secrets <- function(event) !grepl("secret", event$msg)

load_config(file.path("examples", "04-function-references", "lgr.yaml"))
lgr$info("a secret message")  # EXPECT: nothing printed
lgr$info("a public message")  # EXPECT: JSON, the timestamp is a number

# --- 2. a missing function is an error ----------------------------------------
cat("\n--- missing function ---\n")
res <- try(
  load_config(list(loggers = list(root = list(
    appenders = list(class = "AppenderConsole"),
    exception_handler = list(ref = "lgr::no_such_function")
  )))),
  silent = TRUE
)
cat(res)  # EXPECT: names lgr::no_such_function and loggers.root.exception_handler

# --- 3. inline code is rejected -----------------------------------------------
cat("\n--- inline code ---\n")
res <- try(
  load_config("loggers: {root: {exception_handler: {code: 'function(e) NULL'}}}\n"),
  silent = TRUE
)
cat(res)  # EXPECT: says that `code` is not supported and refers to `ref`

# --- 4. a list config can contain functions -----------------------------------
cat("\n--- function in a list ---\n")
load_config(list(loggers = list(root = list(
  appenders = list(class = "AppenderConsole"),
  filters = list(function(event) event$level <= 300)
))))
lgr$info("hidden")   # EXPECT: nothing printed
lgr$warn("visible")  # EXPECT: printed

# --- cleanup ------------------------------------------------------------------
basic_config()
