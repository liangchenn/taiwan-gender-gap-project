#' README
#' ======
#' - author: Liang-Cheng Chen <liangcheng[at]ntu.edu.tw>
#' - created_at: 2024-05-22
#' 
#' 
#' What does this file do?
#' =======================
#' This file contains the pipeline function for collecting basic infos for physicians.
#' The data will contains:
#'  1. identifiers: ROC, gender, home city
#'  2. metrics: salary
#' 
#' 
#' What does this file take?
#' =========================
#' - Raw Data:
#'    - OPDTE intermediate data in data/raw/OPDTE
#'    - ENROL raw data
#' 
#' 
#' What does this file output?
#' ===========================
#' - Enrollment Pipeline function for script to use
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

log_info <- get_logger(name_ = "enrol-pipeline", logfile_ = LOG_FILE, level_ = "INFO")
log_error <- get_logger(name_ = "enrol-pipeline", logfile_ = LOG_FILE, level_ = "ERROR")



# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)



# Utils -------------------------------------------------------------------

# (1) NHI data path
source("src/nhi-path.R")



# Pipeline ----------------------------------------------------------------


#' create_physician_enrollment_dataset()
#' =====================================
#' 
#' Physicians enrollment data extractor.
#' 
#' Match the doctors/physicians' OPDTE (clinic) monthly records,
#' filter the doctors enrollment information, including:
#'   - basic characteristics: gender, city, 
#'   - metrics: salary amount in NHI
#' 
#' @param enrollment_filepath (str): The target raw enrollment data.
#' @param opdte_intermediate_filepath (str): The target OPDTE intermediate data.
#' 

create_physician_enrollment_dataset <- function(
    enrollment_filepath,
    opdte_intermediate_filepath
    
) {
  
  # opdte intermediate data
  opdte_data <- arrow::open_dataset(opdte_intermediate_filepath) %>%
    select(PRSN_ID) %>%
    mutate(ID = as.character(PRSN_ID)) %>%
    distinct()
  
  # enrollment data
  data <- arrow::open_dataset(enrollment_filepath)
  
  target_data <- data %>%
    
    # since the data column names may be lower/upper cases,
    # for this stupid inconsistency, we have to unify the column names
    # Here unify to upper case
    dplyr::rename_with(toupper) %>%
    
    # require columns
    select(
      PREM_YM,
      ID, ID1, ID_S, ID_ROC, ID_STATUS, ID_BIRTHYM,
      ID1_UNIT, ID1_IDENT, HOME_CITY,
      ID1_AMT, TOT_UNIT_PREM,
      # other info that could be use in the future
      UNIT_ID, UNIT_PREM, INS_PREM
    ) %>%
    
    # filter for valid data
    filter(
      ID == ID1,
      ID_STATUS == 1
    ) %>%
    
    # filter for only doctors/physicians data
    inner_join(opdte_data, by = c("ID")) %>%
    
    # identifier columns appending
    mutate(
      date = lubridate::ym(PREM_YM),
      year = year(date),
      month = month(date)
    ) %>%
    
    # characteristic info appending
    mutate(
      birth_year = lubridate::ym(ID_BIRTHYM),
      current_year = lubridate::ym(PREM_YM),
    ) %>%
    collect()
  
  return(target_data)
}






# Testing Area ------------------------------------------------------------

#' NOTE:
#' =====
#' Comment out this section before you run the script


# target_year <- 2020
# target_month <- 1
# 
# enroll_file <- nhi_path("ENROL", target_year, target_month)
# opdte_file <- sprintf("data/raw/OPDTE/year=%d/month=%02d/part-0.parquet", target_year, target_month)
# 
# 
# s = Sys.time()
# tester_df <- create_physician_enrollment_dataset(enroll_file, opdte_file)
# e = Sys.time()
# print(e-s)
# 
# setDT(tester_df)
# 
# tester_df[, age := lubridate::time_length(current_year - birth_year, unit = 'year')]
# 
# 
# 
# lowest_case <- tester_df[ID1_AMT < 2000]
# 
# 







