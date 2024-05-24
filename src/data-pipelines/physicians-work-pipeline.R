#' README
#' ======
#' 
#' What does this file do?
#' =======================
#' This file contains the pipeline function for creating data for physicians.
#' The data will contains:
#'  1. Basic info for doctors
#'  2. Monthly working dates, 
#'  3. 
#' 
#' 
#' What does this file take?
#' =========================
#' - Raw Data:
#'    - OPDTE
#'    - ENROL
#' 
#' 
#' 
#' What does this file output?
#' ===========================
#' - Pipeline function for script to use
#' 



# Setups ------------------------------------------------------------------

# (1) working directory

WORKING_DIR_PATH <- fs::path("E:/H111235/liangcheng/gender-gap/")

if (fs::dir_exists(WORKING_DIR_PATH)) {
  setwd(WORKING_DIR_PATH)
  message(sprintf("Successfully set the cwd to %s", WORKING_DIR_PATH))
} else {
  message(sprintf("%s not exists, please check the directory path.", WORKING_DIR_PATH))
}


# (2) script logger

source("R/logger.R")

LOG_FILE <- sprintf("log/output-%s.log", Sys.Date())

log_info <- get_logger(name_ = "work-pipeline", logfile_ = LOG_FILE, level_ = "INFO")
log_error <- get_logger(name_ = "work-pipeline", logfile_ = LOG_FILE, level_ = "ERROR")



# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)



# Utils -------------------------------------------------------------------


#' nhi_path()
#' 
#' NHI data files finder.
#' 
#' @param data_file_pattern (str): The target file pattern (prefix).
#' @param year (int): The target year, could be ROC or western year.
#' @param month (int): The target month.
#' @param data_type (str): PARQUET or CSV. Default to use PARQUET.
#' @param data_folder (str): Raw data folder. Default to E:/H111235/data/
#' 
nhi_path <- function(
    data_file_pattern,
    year,
    month,
    data_type="PARQUET",
    data_folder="E:/H111235/data/"
) {
  
  # Handle arguments
  
  # (0) Data types
  ACCEPTABLE_TYPES <- c("PARQUET", "CSV")
  if (!data_type %in% ACCEPTABLE_TYPES) {
    message(sprintf("%s not in acceptable data types: %s", data_type, ACCEPTABLE_TYPES))
    return()
  }
  
  # (1) File pattern
  ACCEPTABLE_FILE_PATTERNS <- c("OPDTE", "ENROL")
  if (!data_file_pattern %in% ACCEPTABLE_FILE_PATTERNS) {
    message(sprintf("%s not in acceptable patterns: %s", data_file_pattern, ACCEPTABLE_FILE_PATTERNS))
    return()
  }
  
  # (2) Year
  if (year <= 1800) {
    # currently set the threshold to 1800
    # to identify whether using ROC or western year or not
    roc_year <- year
  } else {
    # convert to ROC year if using western year
    roc_year <- year - 1911
  }
  
  # (3) Month
  if (!month %in% 1:12) {
    message(sprintf("Month %d is not a valid month", month))
  }
  
  target_file_pattern <- sprintf("H_NHI_%s%d%02d", data_file_pattern, roc_year, month)
  # print(target_file_pattern)
  
  files <- list.files(
    path = fs::path(sprintf("%s/%s", data_folder, data_type)), 
    pattern = target_file_pattern, 
    full.names = T
  )
  
  return(files)
}



# Main --------------------------------------------------------------------


#' (1) The OPDTE Data
#' ==================
#' - File Pattern: H_NHI_OPDTE{year}{month}_[10, 20, 30]_0.parquet
#'    - year: ROC year, could be 2 or 3 digits
#'    - month: 2 digits, 0 padded
#'    
#' - Each month will have 3 files
#' 

OPDTE_FILE_PATTERN <- "OPDTE"










#' (2) The Enrollmebt Data
#' =======================
#' - File Pattern: H_NHI_ENROL{year}{month}_0.parquet
#'    - year: ROC year, 2 or 3 digits
#'    - month: 2 digit, 0 padded
#'    
#' - Each month will have only 1 file

ENROLLMENT_FILE_PATTERN <- "ENROL"




# Pipeline ----------------------------------------------------------------

create_physician_work_dataset <- function(filepath) {
  
  data <- arrow::open_dataset(filepath)
  
  target_data <- data %>%
    
    # since the data column names may be lower/upper cases,
    # for this stupid inconsistency, we have to unify the column names
    # Here unify to upper case
    dplyr::rename_with(toupper) %>%
    
    # remove invalid entries, 
    # note that HOSP_ID may be int/str, unify to str to remove inconsistency
    mutate(HOSP_ID = as.character(HOSP_ID)) %>%
    filter(HOSP_ID != "") %>%
    
    # require columns
    select(FUNC_DATE, HOSP_ID, FUNC_TYPE, PRSN_ID, T_DOT, PART_DOT) %>%
    
    # identifier columns appending
    mutate(
      date = lubridate::ymd(FUNC_DATE),
      year = year(date),
      month = month(date),
      day = day(date),
      isoweek = isoweek(date),
      weekday = wday(date),
      is_weekend = ifelse(weekday >= 6, 1, 0)
    ) %>%
    
    # metrics aggregation/calculation
    group_by(year, month, isoweek, is_weekend, FUNC_TYPE, HOSP_ID, PRSN_ID) %>%
    summarise(
      # NHI Dots
      total_dots = sum(T_DOT, na.rm = T),
      total_partial_dots= sum(PART_DOT, na.rm = T),
      # working info
      n_visits = n(),
      n_work_days = n_distinct(date)
    ) %>%
    collect()
  
  return(target_data)
}






# Testing Area ------------------------------------------------------------

#' NOTE:
#' =====
#' Comment out this section before you run the script



# 
# create_physician_work_dataset <- function(filepath) {
#   
#   data <- arrow::open_dataset(filepath)
#   
#   target_data <- data %>%
#     
#     # remove invalid entries
#     filter(HOSP_ID != "") %>%
#     
#     # require columns
#     select(FUNC_DATE, HOSP_ID, FUNC_TYPE, PRSN_ID, T_DOT, PART_DOT) %>%
#     
#     # identifier columns appending
#     mutate(
#       date = lubridate::ymd(FUNC_DATE),
#       year = year(date),
#       month = month(date),
#       day = day(date),
#       isoweek = isoweek(date),
#       weekday = wday(date),
#       is_weekend = ifelse(weekday >= 6, 1, 0)
#     ) %>%
#     
#     # metrics aggregation/calculation
#     group_by(year, month, isoweek, is_weekend, FUNC_TYPE, HOSP_ID, PRSN_ID) %>%
#     summarise(
#       # NHI Dots
#       total_dots = sum(T_DOT, na.rm = T),
#       total_partial_dots= sum(PART_DOT, na.rm = T),
#       # working info
#       n_visits = n(),
#       n_work_days = n_distinct(date)
#     ) %>%
#     collect()
#   
#   return(target_data)
# }


# 
# files <- nhi_path(OPDTE_FILE_PATTERN, 100, 12)
# 
# files
# 
# 
# target_year <- 100
# target_month <- 12
#
# log_info("start loading")
# data_list <- lapply(files, process_data)
# log_info("end loading")
# 
# df <- rbindlist(data_list)
# 
# tmp <- head(df)
# 
# folder <- sprintf("data/raw/OPDTE/year=%d/")
# 
# arrow::write_dataset(df, "data/raw/OPDTE/year=2011/month=12/")
# 
# 
# tmp <- arrow::read_parquet("data/raw/OPDTE/year=2011/month=12/part-0.parquet")
# 
# 
# 
# 
# 
# 
# table_df <- df %>%
#   dcast(year ~ month, value.var = "n_visits", fun.aggregate = sum)
# 
# table_df
# 
# round(table_df / sum(table_df), 3)
# 
# 
# 
