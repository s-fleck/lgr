#' A Fully Featured Logging Framework for R
#'
#' For details please refer to `vignette("lgr", package = "lgr")`.
#'
#' @section Configuration:
#'
#' When lgr is loaded, the root logger logs to the console. To use a config file
#' (see [config]), call [`lgr::load_config()`][load_config] once at the start of a
#' script. Packages should never do that. The option `lgr.default_config` and the
#' environment variable `LGR_DEFAULT_CONFIG` have no effect without that call.
#'
#' @section Options:
#'
#' You can also set these options in your `.Rprofile` to make them permanent.
#' Some options can also be set via environment variables (The environment
#' variables are only used if the option is not set manually from R).
#'
#' \describe{
#'   \item{`lgr.colors`}{a `list` of `functions` used for coloring the log
#'     levels in console output. Usually these will be functions from the
#'     package **crayon**}
#'   \item{`lgr.log_levels`}{A named `integer` vector of log levels that are
#'     known to lgr for labeling, setting thresholds, etc... . Instead of
#'     modifying this option manually use [add_log_levels()] and
#'     [remove_log_levels()]}
#'  \item{`lgr.default_threshold`}{
#'    `character` or `integer` scalar. The minimum [log level][log_levels] that
#'    should be processed by the root logger in scripts that use lgr without a
#'    config, unless they set a threshold themselves. Defaults to the value of the
#'    environment variable `LGR_DEFAULT_THRESHOLD` if it is set, or else to `400`
#'    (`"info"`). This has no effect on configs. To change the level of a config
#'    from outside, use `threshold: ${LOG_LEVEL:-info}` in the config.
#'  }
#'  \item{`lgr.default_config`}{
#'    The config that [load_config()] applies if it is called without arguments:
#'    a path to a YAML/JSON file, a `character` scalar containing YAML/JSON, or a
#'    `list`. See [config] for details. If this is not set, the environment
#'    variable `LGR_DEFAULT_CONFIG` is used.
#'  }
#'  \item{`lgr.suspend_logging`}{`TRUE` or `FALSE`. Suspend all logging for
#'    all loggers. Defaults to the `TRUE` if the environment variable
#'    `LGR_SUSPEND_LOGGING` is set to `"TRUE"`. Instead of modifying this
#'    option manually use [suspend_logging()] and [unsuspend_logging()]}
#'  \item{`lgr.user`}{a `character` scalar. The default username for
#'     `lgr::get_user()`.
#'   }
#' }
#'
#' @keywords internal
#' @importFrom stats setNames
"_PACKAGE"




#' @export lgr
NULL

.onLoad <- function(...){

  # dyn s3 methods ------------------------------------------------------
  dyn_register_s3_method("data.table", "as.data.table", "LogEvent")
  dyn_register_s3_method("data.table", "as.data.table", "event_list")
  dyn_register_s3_method("tibble", "as_tibble", "LogEvent")


  # options -------------------------------------------------------------
  op <- options()
  op.this <- list()



  # +- colors --------------------------------------------------------------
    if (requireNamespace("crayon", quietly = TRUE) && crayon::has_color()){
      style_error   <- crayon::make_style("#BB3333", colors = 256)
      style_fatal   <- function(...) style_error(crayon::bold(...))
      style_warning <- crayon::make_style("#EEBB50", colors = 256)
      style_subtle  <- crayon::make_style(grDevices::grey(0.5), grey = TRUE)
      style_accent  <- crayon::make_style("#ca2c92", colors = 256)
      col_nchar     <- crayon::col_nchar

      op.this[["lgr.colors"]] <- list(
        "fatal" = style_fatal,
        "error" = style_error,
        "warn"  = style_warning,
        "debug" = style_subtle,
        "trace" = style_subtle
      )
    } else {
      style_fatal   <- function(...) paste(...)
      style_error   <- style_fatal
      style_warning <- style_fatal
      style_subtle  <- style_fatal
      style_accent  <- style_fatal
      col_nchar     <- function(...) nchar(...)

      op.this[["lgr.colors"]] = list()
    }

    # make color functions available inside the package
    assign("style_fatal", style_fatal, envir = parent.env(environment()))
    assign("style_error", style_error, envir = parent.env(environment()))
    assign("style_warning", style_warning, envir = parent.env(environment()))
    assign("style_subtle", style_subtle, envir = parent.env(environment()))
    assign("style_accent", style_accent, envir = parent.env(environment()))
    assign("col_nchar", col_nchar, envir = parent.env(environment()))


  # +- log_levels --------------------------------------------------------------
    op.this[["lgr.log_levels"]] <- c(
      "fatal" = 100L,
      "error" = 200L,
      "warn"  = 300L,
      "info"  = 400L,
      "debug" = 500L,
      "trace" = 600L
    )


    # must be set before `LGR_DEFAULT_THRESHOLD` is read, which can be a level name
    if (!"lgr.log_levels" %in% names(op)) options(op.this["lgr.log_levels"])


  # +- options from envars -------------------------------------------------
    op.this[["lgr.suspend_logging"]]   <- get_envar_suspend_logging()
    op.this[["lgr.default_threshold"]] <- get_envar_default_threshold() %||% 400L


  # +- set options (if they were not set manually before) ------------------
    toset <- !(names(op.this) %in% names(op))
    if(any(toset)) options(op.this[toset])



  # root looger -------------------------------------------------------------
    assign(
      "root",
      LoggerRoot$new("root", threshold = NA),  # threshold cannot be null
      envir = loggers
    )
    assign(
      "lgr",
      get_logger("root"),
      envir = parent.env(environment())
    )

    # Configs are only applied by `load_config()`, because packages that depend
    # on lgr cannot be loaded at this point.
    basic_config()
}




# threshold of the root logger if there is no config
get_default_threshold <- function(){
  standardize_default_threshold(
    getOption("lgr.default_threshold"),
    "Option 'lgr.default_threshold'"
  ) %||%
    get_envar_default_threshold() %||%
    400L
}




# returns `NULL` if `x` is not set or not valid
standardize_default_threshold <- function(x, label){
  if (is.null(x)){
    return(NULL)
  }

  if (is_scalar_character(x) && !is_threshold(x)){
    number <- suppressWarnings(as.integer(x))
    x <- if (is.na(number)) tolower(x) else number
  }

  if (!is_threshold(x)){
    warning(
      label, " is set to ", preview_object(x), ", which is not a valid threshold",
      call. = FALSE
    )
    return(NULL)
  }

  standardize_threshold(x)
}




# get environment variables -----------------------------------------------

get_envar_suspend_logging <- function(){
  envar_suspend_logging <- toupper(Sys.getenv("LGR_SUSPEND_LOGGING"))

  if (identical(envar_suspend_logging, "TRUE")){
    TRUE
  } else if (
    is.na(envar_suspend_logging) ||
    identical(envar_suspend_logging, "FALSE") ||
    is_blank(envar_suspend_logging)
  ){
    FALSE
  } else {
    warning(
      "Environment variable 'LGR_SUSPEND_LOGGING' is set to '", envar_suspend_logging,
      "' but must be either 'TRUE' or 'FALSE'",  call. = FALSE)
    FALSE
  }
}




get_envar_default_threshold <- function(){
  envar_default_threshold <- Sys.getenv("LGR_DEFAULT_THRESHOLD")

  if (is_blank(envar_default_threshold)){
    NULL
  } else {
    standardize_default_threshold(
      envar_default_threshold,
      "Environment variable 'LGR_DEFAULT_THRESHOLD'"
    )
  }
}
