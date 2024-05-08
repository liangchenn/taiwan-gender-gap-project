#' @README
#' -------
#'
#' What does this file do?
#' =======================
#' This script defines functions to list and load data files for clinic and enrollment data. 
#' It can handle different data types and time periods, 
#' including clinic data with date format "OPDTEYYYMM.parquet" 
#' and enrollment data with date format "ENROLLYYY.parquet".
#'
#'
#' What does this file output?
#' ===========================
#' - functions:
#'   - list_files_with_type_and_time()
#'   - open_nhi_opdte_dataset()
#'   - open_nhi_enroll_dataset()
#'   - validate_year_month()

#' - variables:
#'   - DATA_FOLDER
#'   - CLINIC_FILE_PATTERN
#'   - ENROLL_FILE_PATTERN


# Packages ------------------------------------------------------------------------------------
library(arrow)


# Setups --------------------------------------------------------------------------------------

# data location
DATA_FOLDER = ""

# file patterns
CLINIC_FILE_PATTERN = "OPDTE"
ENROLL_FILE_PATTERN = "ENROLL"

# logger functions
source("src/logger.R")

LOG_FILE = "log/data-loader-output.log"
LOGGER_NAME = "dataloader"

log_info <- get_logger(name_ = LOGGER_NAME, logfile_ = LOG_FILE, level_ = "INFO")
log_warn <- get_logger(name_ = LOGGER_NAME, logfile_ = LOG_FILE, level_ = "WARN")
log_error <- get_logger(name_ = LOGGER_NAME, logfile_ = LOG_FILE, level_ = "ERROR")


# Functions -----------------------------------------------------------------------------------



#' **list_files_with_type_and_time()**
#' List files with given data type and time
#'
#' This function lists files in data folder for given data type and time.
#'
#' @param data_type (str) {OPDTE, ENROL}
#' @param year (int | str) western YYYY format
#' @param month (int | str) 1 ~ 12
#' @param data_format (str) {CSV, PARQUET}, default to 'PARQUET'
#' @param data_folder (str | fs::path) data folder, default to ''
#' 
#' @return a character vector of file paths
#'
#' @examples
#' # List files for 2020-01
#' list_files_with_type_and_time(data_type='OPDTE', year=2020, month=1, data_format='PARQUET', data_folder=DATA_FOLDER)
#' 
list_files_with_type_and_time <- function(
  data_type,    # {OPDTE, ENROL}
  year,         # western YYYY format integer
  month,        # integer 1 ~ 12
  data_format = "PARQUET", # {CSV, PARQUET}
  data_folder = DATA_FOLDER
) {

  # convert year, month to formatted string
  year <- sprintf("%d", as.integer(year) - 1911)
  month <- sprintf("%02d", as.integer(month))

  # handle different year-month format for different data types
  if (data_type == "OPDTE") {
    # clinic data: OPDTEYYYMM.parquet
    file_pattern = sprintf("%s%s%s", data_type, year, month)
  } else if (data_type == "ENROLL") {
    # enrollment data: ENROLLYYY.parquet
    file_pattern = sprintf("%s%s", data_type, year)
  } else {
    # data type mis-specified case
    log_info(sprintf("The data type: %s is not in {OPDTE, ENROLL}.", data_type))
    return()
  }

  # retrieve all files from data path =  data_folder/data_format/
  raw_data_path <- sprintf("%s/%s/", data_folder, data_format)
  files <- list.files(raw_data_path, pattern = file_pattern, full.names = T)

  if (!length(files)) {
    # empty data case
    log_info(sprintf("Found 0 files for %s-%s in folder: %s", year, month, raw_data_path))
  }

  return(files)
}



#' **open_nhi_opdte_dataset()**
#' Retrieve all clinic data files for a given year and month
#'
#' This function lists all clinic data files in the data folder for a given year
#' and month.
#'
#' @param year (int | str) western YYYY format
#' @param month (int | str) 1 ~ 12
#' @param data_folder (str | fs::path) data folder
#' 
#' @return a list of target arrow dataset object
#'
#' @examples
#' # Retrieve all files for 2020-01
#' open_nhi_opdte_dataset(year=2020, month=1)
#' 
open_nhi_opdte_dataset <- function(
  year,  # western YYYY format integer
  month, # integer 1 ~ 12
  data_folder = DATA_FOLDER # data folder
) {

  # year, month validation
  validate_year_month(year, month)

  # list files
  files <- list_files_with_type_and_time(
    data_type = "OPDTE",
    year = year,
    month = month,
    data_format = "PARQUET",
    data_folder = data_folder
  )

  # open dataset
  data_list <- lapply(files, arrow::open_dataset)

  return(data_list)
}



#' Retrieve all enrollment data files for a given year
#'
#' This function lists all enrollment data files in the data folder for a given year.
#'
#' @param year (int | str) western YYYY format
#' @param data_folder (str | fs::path) data folder
#' 
#' @return a list of target arrow dataset object
#'
#' @examples
#' # Retrieve all files for 2020
#' open_nhi_enroll_dataset(year=2020)
#' 
open_nhi_enroll_dataset <- function(
  year,  # western YYYY format integer
  data_folder = DATA_FOLDER # data folder
) {

  # year validation
  validate_year(year, month=1)

  # list files
  files <- list_files_with_type_and_time(
    data_type = "ENROLL",
    year = year,
    month = 1,
    data_format = "PARQUET",
    data_folder = data_folder
  )

  # open dataset
  data_list <- lapply(files, arrow::open_dataset) 

  return(data_list)
}


#' **validate_year_month()**
#' Validate the year and month.
#'
#' This function validates the year and month.
#' Raise error if year or month is invalid, return None if valid.
#'
#' @param year (int | str) western YYYY format
#' @param month (int | str) 1 ~ 12
#'
#' @return None
#'
#' @examples
#' # Validate year and month
#' validate_year_month(year=2020, month=1)
#' 
validate_year_month(year, month) {

  YEAR_LOWER_LIMIT = 1900
  YEAR_UPPER_LIMIT = 2100

  year <- as.integer(year)
  month <- as.integer(month)
  if (year <  YEAR_LOWER_LIMIT || year > YEAR_UPPER_LIMIT || month < 1 || month > 12) {
    msg <- sprintf("Invalid year or month: %d-%d", year, month)
    log_error(msg)
    stop(msg)
  }
  return()
}

# Main ----------------------------------------------------------------------------------------

# remove unused variables when being imported/sourced
variables_to_import <- c(
  # CONSTANTS
  "DATA_FOLDER",
  "CLINIC_FILE_PATTERN",
  "ENROLL_FILE_PATTERN",
  # FUNCTIONS
  "list_files_with_type_and_time",
  "open_nhi_opdte_dataset",
  "open_nhi_enroll_dataset",
  "validate_year_month"
)

rm(list = ls()[!ls() %in% variables_to_import])


# Testing -------------------------------------------------------------------------------------

