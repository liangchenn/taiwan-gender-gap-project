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
#' - OPDTE intermediate data in data/raw/year={yyyy}/month={mm}/part-0.parquet
#' 
#' 


# Pipeline ----------------------------------------------------------------

source("src/data-pipelines/physicians-work-pipeline.R")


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

LOG_FILE <- sprintf("log/work-pipeline-%s.log", Sys.Date())

log_info <- get_logger(name_ = "create-physician-data", logfile_ = LOG_FILE, level_ = "INFO")
log_error <- get_logger(name_ = "create-physician-data", logfile_ = LOG_FILE, level_ = "ERROR")



# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)





# Main --------------------------------------------------------------------

TASK <- "OPDTE"

start_year <- 2020
end_year <- 2000

target_years <- start_year:end_year


for (year in target_years) {
  
  
  log_info(sprintf("Start to processing %s for year=%d", TASK, year))
  
  for (month in 1:12) {
    
    year_month <- sprintf("%d-%02d", year, month)
    
    log_info(sprintf("...processing for %s", year_month))
    
    if (fs::file_exists(sprintf("data/raw/OPDTE/year=%d/month=%02d/part-0.parquet", year, month))) {
      log_info(sprintf("%s file already exists, proceed to next month", year_month))
      next
    }
    
    target_files <- nhi_path(OPDTE_FILE_PATTERN, year, month)
    
    if (!length(target_files)) {
      # skip empty case
      log_info(sprintf("...found no files for %s", year_month))
      next
    }
    
    log_info(sprintf("...found %d files, start to load data", length(target_files)))
    
    tryCatch(
      {
        # main process
        data_list <- lapply(target_files, create_physician_work_dataset)
        log_info(sprintf("...finished loading all files for %s", year_month))
        
        df <- rbindlist(data_list, fill = T)
        
        
        output_folder <- fs::path(sprintf("data/raw/OPDTE/year=%d/month=%02d", year, month))
        arrow::write_dataset(df, output_folder)
        log_info(sprintf("...saving data to %s", output_folder))
        
      }, error = function(err) {
        
        log_error(sprintf("...Error occurred for %s: %s", year_month, err))
        
      }, finally = {
        # release unused memory
        if (exists("data_list")) {
          rm(data_list)
        }
        if (exists("df")) {
          rm(df)
        }
        gc()
        
      }
    )
  
  }
  
}


# 
# tmpfiles <- nhi_path("OPDTE", 2020, 1)
# 
# tmpfiles2 <- nhi_path("OPDTE", 2010, 1)
# 
# create_physician_work_dataset(tmpfiles[1])
# 
# 
# tmp <- open_dataset(tmpfiles[1]) %>%
#   head(10) %>%
#   collect()
#  
# 
# tmp2 <- open_dataset(tmpfiles2[1]) %>%
#   head(10) %>%
#   rename_with(tolower) %>%
#   collect()
# 
# 
# 
# tmpp <- sample_n(df, 20)
# 
# 
# 
# validate_df <- df %>% dcast(year ~ month, value.var = 'n_visits', fun.aggregate = sum)
# 
# 
# 
# 




