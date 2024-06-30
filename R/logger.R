#' @README
#' -------
#'
#' What does this file do?
#' =======================
#' This script create get_logger() function to return customized logger function
#' that be used in later applications.
#'
#'
#' What does this file output?
#' ===========================
#' - get_logger() function
#' - create log/ folder


# Functions -----------------------------------------------------------------------------------

#' **get_logger()**
#' Create a Logger Function
#'
#' This function generates a logger function that writes messages to both the console
#' and a specified log file.
#'
#' @param name Default identifier for the source of log messages, default to 'main'.
#' @param level Default log level (e.g., 'INFO', 'ERROR'), default to 'INFO'.
#' @param logfile Path to the log file where messages will be recorded, default to 'logs/{name}/{name}-{date}.log'.
#'
#' @return Returns a function that takes a message and optionally a log level,
#' and writes a formatted log entry to the console and to a log file.
#' The returned logger function has parameters:
#'    - `msg` (the log message),
#'    - `formatted` (whether to use auto {var} formatted string).
#'
#' @examples
#'
#' # create a logger
#' log_info <- get_logger(name='example', level='INFO')
#' log_error <- get_logger(name='example', level='ERROR')
#'
#' # use logger
#' log_info("This is a debug message")
#' log_error("This is an error message")
#'
get_logger <- function(name='main', level='INFO', logfile='') {

  # create custom log function
  log <- function (msg, formatted=TRUE) {

    #time stamp
    ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

    # format log entry
    msg <- ifelse(formatted, format_string(msg), msg)
    entry <- sprintf("[%s][%s][%s]: %s\n", level, ts, name, format_string(msg))
    #' output will be like:
    #' ---
    #' [INFO][1989-06-04 06:04:00][testing]: your custom message.

    # console output
    cat(entry)

    # file output
    if (logfile == "") {
      # if logfile is not assigned, auto save to logs/{name}/{name}-{date}.log
      logdir <- sprintf("logs/%s", name)
      logfile <- sprintf("%s/%s-%s.log", logdir, name, Sys.Date())
      fs::dir_create(logdir)
      fs::file_create(logfile)
    }
    write(entry, logfile, append = T)

  }
  # return a logger function
  return(log)
}


#' **format_string()**
#' Replace `{placeholders} in a string with variable values.
#'
#' This function replaces placeholders in a string, enclosed in curly braces,
#' with the corresponding variable values. The placeholders should match the
#' names of variables in the current environment.
#'
#' @param s A character vector containing the string with placeholders.
#' @return A character vector with placeholders replaced by variable values.
#' @examples
#'           year <- 2024
#'           month <- "June"
#'           format_string("This is {year}, {month}")
format_string <- function(string) {

  placeholders <- stringi::stri_match_all_regex(string, "\\{([^{}]+)\\}")[[1]][, 2]

  for (placeholder in placeholders) {
    # evaluate expression from string
    value <- eval(parse(text = placeholder))
    # replace the placeholder with value from original string
    string <- gsub(paste0("{", placeholder, "}"), value, string, fixed = TRUE)
  }

  return(string)
}


# Main ----------------------------------------------------------------------------------------

# auto create log file directory
if (!fs::dir_exists("log")) {fs::dir_create("log")}
