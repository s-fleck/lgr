# Named reusable components, descendant loggers, propagate, and resetting of
# loggers that are not in the config.
#
# Run interactively, one section at a time.

library(lgr)

# Create a logger BEFORE applying the config, to observe what happens to loggers
# that are not mentioned in the config.
other <- get_logger("other")
other$set_threshold("fatal")
cat("threshold of 'other' before config:", other$threshold, "(100 = fatal)\n")

load_config(file.path("examples", "02-multi-logger-hierarchy", "lgr.yaml"))

# --- shared appender instances --------------------------------------------
cat("\n--- shared component instances ---\n")
root_buffer <- lgr$appenders[[2]]
app_db <- get_logger("app/db")
cat("root's buffer and app/db's buffer are the SAME object:",
    identical(root_buffer, app_db$appenders[[1]]), "\n")  # EXPECT: TRUE

# --- propagate ---------------------------------------------------------------
cat("\n--- app ---\n")
app <- get_logger("app")
app$info("passed on to the appenders of root")
cat("number of buffered events:", length(root_buffer$buffer_events), "\n")  # EXPECT: 1

# --- descendant logger config ---------------------------------------------
cat("\n--- app/db ---\n")
cat("app/db threshold:", app_db$threshold, "(NA = all)\n")       # EXPECT: NA
cat("app/db propagate:", app_db$propagate, "\n")                 # EXPECT: FALSE
cat("app/db parent is 'app':", identical(app_db$parent$name, "app"), "\n")

# force_info filter should upgrade a debug event to info before it reaches
# the buffer appender
app_db$debug("this gets force-upgraded to info by the filter")
last_event <- root_buffer$buffer_events[[length(root_buffer$buffer_events)]]
cat("number of buffered events:", length(root_buffer$buffer_events), "\n")  # EXPECT: 2
cat("last buffered event level:", last_event$level, "(400 = info)\n")  # EXPECT: 400

# --- loggers that are not in the config -------------------------------------
cat("\n--- loggers that are not in the config ---\n")
cat("threshold of 'other' after config (inherited from root):", other$threshold, "\n")  # EXPECT: 400 (info)

# --- cleanup ---------------------------------------------------------------
lgr$config(NULL)
app$config(NULL)
app_db$config(NULL)
other$config(NULL)
