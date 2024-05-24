#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2022-05-24
#' - last_modified_at:
#' 
#' 
#' What does this file do?
#' =======================
#' - Combined the OPDTE and ENROL intermediate data
#' - Generate the annual physicians data sets for gender salary difference estimation.
#' 
#' 
#' What does this file take?
#' =========================
#' - Intermediate data sets:
#'   - OPDTE: data/raw/OPDTE/year={yyyy}/month={mm}/part-0.parquet
#'   - ENROL: data/raw/ENROL/year={yyyy}/month={mm}/part-0.parquet
#' 
#' 
#' What does this file output?
#' ======================================
#' - Processed annual data for estimation in data/processed/
#' 


# Setups ------------------------------------------------------------------

rm(list = ls()); gc()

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

LOG_FILE <- sprintf("log/create-estimation-data-%s.log", Sys.Date())

log_info <- get_logger(name_ = "create-estimation-data", logfile_ = LOG_FILE, level_ = "INFO")
log_error <- get_logger(name_ = "create-estimation-data", logfile_ = LOG_FILE, level_ = "ERROR")



# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(lubridate)



# Functions ----------------------------------------------------------------

create_estimation_dataset <- function(year, month) {
  
  # files were stored with western yyyy format, convert ROC year to western format
  year <- fifelse(year <= 1800, year + 1911, year)
  
  opdte_inter_file <- sprintf("data/raw/OPDTE/year=%d/month=%02d/part-0.parquet", year, month)
  enrollment_inter_file <- sprintf("data/raw/ENROL/year=%d/month=%02d/part-0.parquet", year, month)
  
  
  # open data: first filter for current year-month, estimated to lose 5% of entries
  opdte_data <- arrow::open_dataset(opdte_inter_file) %>%
    filter(year == year, month == month)
  
  enroll_data <- arrow::open_dataset(enrollment_inter_file) %>%
    filter(year == year, month == month)
  
  # merge data
  target_data <- opdte_data %>%
    inner_join(enroll_data, by = c("PRSN_ID", "year", "month")) %>%
    collect()
  
  
  return(target_data)
}



# Main --------------------------------------------------------------------


start_year <- 2020
end_year <- 2020

years <- start_year:end_year

for (year in years) {
  
  log_info(sprintf("Start for year: %d", year))
  
  for (month in 1:12) {
    
    tryCatch(
      {
        log_info(sprintf("...start merging for month: %d", month))
        
        target_df <- create_estimation_dataset(year, month)
        
        log_info("...finished merging")
        
        output_folder <- "data/processed/monthly-work-salary"
        output_filepath <- sprintf("%s/data-%d-%02d.parquet", output_folder, year, month)
        
        if (!fs::dir_exists(output_folder)) {
          fs::dir_create(output_folder)
        }
        
        arrow::write_parquet(target_df, output_filepath)
        log_info(sprintf("...saved file to %s", output_filepath))
      
      }, error = function(err) {
        log_error(sprintf("...error at %d-%02d: %s", year, month, err))
        
      }, finally = {
        if (exists("target_df")) {
          rm(target_df); gc()
        }
      }
      
    ) # end of tryCatch
  
  
  } # end of month loop
} # end of year loop









# Testing -----------------------------------------------------------------


s <- Sys.time()
tmp <- create_estimation_dataset(2020, 1)
e <- Sys.time()
print(e-s)











