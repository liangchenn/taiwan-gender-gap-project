#' README
#' ======
#' 
#' What does this file do?
#' =======================
#' This script creates the require Physicians working data sets.
#' The data sets will be used for gender salary gap estimation.
#' 
#' 
#' What does this file take?
#' =========================
#' - Raw Data: OPDTE[89-109], ENROL[89-109]
#' - Data Pipelines:
#'    - physicians-work
#' 
#' 
#' What does this file output?
#' ===========================
#' - OPDTE intermediate data in data/raw/year={yyyy}/part-0.parquet
#' 
#' 



# Setups ------------------------------------------------------------------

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

log_info <- get_logger(name = "create-physician-data", level = "INFO")
log_error <- get_logger(name = "create-physician-data", level = "ERROR")


# (3) arrow helper

source("src/arrow_helpers.R")


# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(stringr)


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


process_single_year <- function(target_year) {
  
  # get files
  target_files <- find_opdte_file_by_year(target_year)
  log_info(sprintf("...found %d files for year %d", length(target_files), target_year))
  
  # if (length(target_files) == 0) {
  #   log_info(sprintf("......skipping year %d", target_year))
  #   return()
  # }
  
  # main
  data <- open_dataset_fix_sch(target_files)
  
  target_data <- data %>%
    
    # since the data column names may be lower/upper cases,
    # for this stupid inconsistency, we have to unify the column names
    # Here unify to upper case
    dplyr::rename_with(toupper) %>%
    
    # remove invalid entries, 
    # note that HOSP_ID may be int/str, unify to str to remove inconsistency
    mutate(HOSP_ID = as.character(HOSP_ID), FUNC_DATE = as.character(FUNC_DATE)) %>%
    filter(HOSP_ID != "") %>%
    
    # require columns
    select(FUNC_DATE, HOSP_ID, FUNC_TYPE, PRSN_ID, T_DOT, PART_DOT) %>%
    
    # metrics aggregation/calculation
    group_by(FUNC_DATE, FUNC_TYPE, HOSP_ID, PRSN_ID) %>%
    summarise(
      # NHI Dots
      total_dots = sum(T_DOT, na.rm = T),
      total_partial_dots= sum(PART_DOT, na.rm = T),
      # working info
      n_visits = n()
    ) %>%
    mutate(
      year = substr(FUNC_DATE, 1, 4) |> as.integer(),
      month = substr(FUNC_DATE, 5, 6) |> as.integer()
    ) %>%
    filter(year == target_year) %>%
    collect()
  
}




# Main --------------------------------------------------------------------

TASK <- "OPDTE"

start_year <- 2020
end_year <- 2000

target_years <- start_year:end_year


for (year in target_years) {
  
  
  log_info(sprintf("Start to processing %s for year=%d", TASK, year))
  
  
  output_dir <- sprintf("data/raw/OPDTE/year=%d", year)
  output_filepath <- sprintf("data/raw/OPDTE/year=%d/data.parquet", year)
  
  if (!fs::dir_exists(output_dir)) {
    fs::dir_create(output_dir)
  }
  
  if (fs::file_exists(output_filepath)) {
    log_info(sprintf("%s file already exists, proceed to next year", year))
    next
  }
  
  tryCatch(
    {
      log_info("...processing files")
      target_data <- process_single_year(year)
      
      log_info("...saving files")
      arrow::write_parquet(target_data, output_filepath)
      
      
    }, error = function(err) {
      log_error(sprintf("...Error occurred for year %d: %s", year, err))
      
    }, finally = {
      # release unused memory
      if (exists("target_data")) {
        rm(target_data)
      }
      gc()
    }
  )# end of try catch

}



# Testing -----------------------------------------------------------------

s <- Sys.time()
tmp <- process_single_year(2020)
e <- Sys.time()
print(e - s)


