#' @README
#' ======
#' - Author: Liang-Cheng Chen
#' - created_at: 2025-04-25
#' - modified_at:
#'    - 
#'   
#' 
#' What does this file do?
#' =======================
#' - try to identify and create HOSP_ID and UNIT_ID mapping table
#' 
#' What does this file take?
#' =========================
#' - Raw Data: OPDTE[89-109], ENROL[89-109]
#' 
#' 
#' What does this file output?
#' ===========================
#' - save visit-level raw data to `data/visit-level-raw/{year}/{month}.parquet`
#' - save estimated data to `data/`


# Setups ------------------------------------------------------------------

PIPELINE_NAME <- "new-residual-and-decomp"


# (1) working directory

WORKING_DIR_PATH <- fs::path("E:/H111235/liangcheng/gender-gap-new/")

if (fs::dir_exists(WORKING_DIR_PATH)) {
  setwd(WORKING_DIR_PATH)
  message(sprintf("Successfully set the cwd to %s", WORKING_DIR_PATH))
} else {
  message(sprintf("%s not exists, please check the directory path.", WORKING_DIR_PATH))
}


# (2) script logger

source("R/logger.R")

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")
log_error <- get_logger(name = PIPELINE_NAME, level = "ERROR")


# (3) arrow helper

source("src/arrow_helpers.R")


# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(stringr)
library(fixest)


# Functions ----------------------------------------------------------------

find_opdte_file_by_year <- function(year) {
  
  # data location
  DATA_FOLDER <- "E:/H111235/data/PARQUET/"
  
  # year conversion
  roc_year <- fifelse(year < 1911, year, year - 1911)
  
  # file pattern
  file_pattern <- sprintf("OPDTE%d", roc_year)
  
  # path for western doctor
  opdte_files <- list.files(DATA_FOLDER, pattern = file_pattern, full.names = T)
  opdte_files <- opdte_files[str_detect(opdte_files, pattern = "10_0.parquet")]
  
  return(opdte_files)
}


find_enrol_file_by_year <- function(year) {
  
  # data location
  DATA_FOLDER <- "E:/H111235/data/PARQUET/"
  
  # year conversion
  roc_year <- fifelse(year < 1911, year, year - 1911)
  
  # file pattern
  file_pattern <- sprintf("ENROL%d", roc_year)
  
  # path for western doctor
  enrol_files <- list.files(DATA_FOLDER, pattern = file_pattern, full.names = T)
  
  return(enrol_files)
}