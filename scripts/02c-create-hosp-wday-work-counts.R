#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2025-04-07
#' - last_modified_at:
#'
#'
#' What does this file do?
#' =======================
#' - Calculate the week day of each HOSP_ID by (year, month)
#' - data will be like
#' 
#' HOSP_ID, wday_1, wday_2, ..., wday_7
#' ---------------------------------
#' ...
#' 
#'
#' What does this file take?
#' =========================
#' - Intermediate data sets:
#'   - OPDTE: data/raw/OPDTE/year={yyyy}/data.parquet
#'
#'
#' What does this file output?
#' ======================================
#' - Processed annual data in data/processed/work-wday
#'
# Setups ------------------------------------------------------------------

rm(list = ls()); gc()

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

PIPELINE_NAME <- "HOSP_ID-weekday"

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")
log_error <- get_logger(name = PIPELINE_NAME, level = "ERROR")


# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(lubridate)



# Functions ----------------------------------------------------------------

get_opdte_file_by_year <- function(year) {
  
  DATA_FOLDER <- sprintf("data/raw/OPDTE/year=%d/", year)
  
  filepath <- list.files(DATA_FOLDER, pattern = '*.parquet', full.names = T)
  
  return(filepath)
}


process_single_year <- function(target_year) {
  
  
  # load data
  log_info("......loading opdte data")
  opdte_file <- get_opdte_file_by_year(target_year)
  opdte_data <- open_dataset(opdte_file) |> collect() |> as.data.table()
  
  
  # convert to date object
  log_info("......converting with lubridate")
  opdte_data[, date := lubridate::ymd(FUNC_DATE)]
  opdte_data[, wday := wday(date, week_start = 1)]
  
  
  # dcasting the data
  log_info("......dcasting the data")
  opdte_data[, wday_label := paste0("wday_", wday)]
  opdte_data[, wday_dummy := 1]
  
  # dcast_data <- dcast.data.table(
  #   opdte_data, 
  #   year + month + PRSN_ID ~ wday_label, 
  #   value.var = "wday_dummy",
  #   fun.aggregate = sum
  # )
  dcast_data <- dcast.data.table(
    opdte_data, 
    year + month + HOSP_ID ~ wday_label, 
    value.var = "FUNC_DATE",
    fun.aggregate = uniqueN
  )
  
  return(dcast_data)
}





# Main --------------------------------------------------------------------

OVERWRITE = FALSE

start_year <- 2020
end_year <- 2000

years <- start_year:end_year

for (year in years) {
  
  log_info(sprintf("Start for year: %d", year))
  
  
  # format output file destination
  output_folder <- "data/processed/hospital-work-wday/"
  output_filepath <- sprintf("%s/data-%d.parquet", output_folder, year)
  
  if (!fs::dir_exists(output_folder)) {
    fs::dir_create(output_folder)
  }
  
  # check if file exists if not in overwrite mode
  if (!OVERWRITE) {
    if (fs::file_exists(output_filepath)) {
      log_info(sprintf("...year=%d file already exists, proceed to next one", year))
      next
    }
  }
  
  tryCatch(
    {
      log_info("...processing")
      target_df <- process_single_year(year)
      
      log_info("...finished process")
      log_info("...saving data")
      arrow::write_parquet(target_df, output_filepath)
      log_info(sprintf("...saved file to %s", output_filepath))
      
    }, error = function(err) {
      log_error(sprintf("...error at %d: %s", year, err))
      
    }, finally = {
      if (exists("target_df")) {
        rm(target_df); gc()
      }
    }
    
  ) # end of tryCatch
} # end of year loop



# Post-Processing ---------------------------------------------------------

rm(list = ls()); gc()

# combine all annual data
target_files <- list.files(
  "data/processed/hospital-work-wday/", 
  pattern = "\\d+.parquet",
  full.names = T
)

target_df <- arrow::open_dataset(target_files) |>
  collect() |>
  as.data.table()

arrow::write_parquet(target_df, "data/processed/hospital-work-wday/full-hospital-wday-data.parquet")



# Testing -----------------------------------------------------------------

# target_year <- 2020
# 
# # load data
# opdte_file <- get_opdte_file_by_year(target_year)
# opdte_data <- open_dataset(opdte_file) |> collect() |> as.data.table()
# 
# 
# # convert to date object
# opdte_data[, date := lubridate::ymd(FUNC_DATE)]
# opdte_data[, wday := wday(date, week_start = 1)]
# 
# # dcasting the data
# opdte_data[, wday_label := paste0("wday_", wday)]
# opdte_data[, wday_dummy := 1]
# 
# dcast_data <- dcast.data.table(opdte_data, year + month + PRSN_ID ~ wday_label, value.var = "wday_dummy", fun.aggregate = sum)
# 
# dcast_data_2 <- dcast.data.table(opdte_data, year + month + PRSN_ID ~ wday_label, value.var = "FUNC_DATE", fun.aggregate = uniqueN)
# 
# 








