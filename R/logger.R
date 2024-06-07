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
#' @param name_ Default identifier for the source of log messages, default to 'main'.
#' @param logfile_ Path to the log file where messages will be recorded, default to 'log/output.log'.
#' @param level_ Default log level (e.g., 'INFO', 'ERROR'), default to 'INFO'.
#'
#' @return Returns a function that takes a message and optionally a log level,
#' and writes a formatted log entry to the console and to a log file.
#' The returned logger function has parameters:
#'    - `msg` (the log message),
#'    - `name` (identifier for the log source, defaulting to `name_`),
#'    - `logfile` (path to the log file, defaulting to `logfile_`),
#'    - `level` (log level, defaulting to `level_`),
#'    - `formatted` (whether to use auto {var} formatted string).
#'
#' @examples
#' # Create a logger
#' my_logger <- get_logger(name_='example', logfile_='log/example.log', level_='DEBUG')
#'
#' # Use logger
#' my_logger("This is a debug message")
#' my_logger("This is an error message", level = "ERROR")
#'
get_logger <- function(name_='main', logfile_='log/output.log', level_='INFO') {
  # create function
  log <- function (msg, name = name_, logfile = logfile_, level = level_, formatted=TRUE) {

    #time stamp
    ts <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

    # format log entry
    msg <- ifelse(formatted, format_string(msg), msg)
    entry <- sprintf("%s: [%s][%s]: %s\n", level, ts, name, format_string(msg))

    # stdout output
    cat(entry)

    # file output
    if (logfile != "") {
      write(entry, logfile, append = T)
    }
  }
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
