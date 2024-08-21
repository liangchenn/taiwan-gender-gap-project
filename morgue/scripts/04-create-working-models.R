#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-06-04
#' - last_modified_at:
#'
#' What does this file do?
#' =======================
#' - Create working model vector for each (year, hospital, func_type, prsn_id)
#' - Current methods
#'   1. week-weekend vector (dim: 52 weeks, 52 weekends) e.g. [3, 1, 4, 0, ...., 4, 1]
#'      - [work days in week1, work days in weekend1, ...]
#'   2. week-weekend vector (dim: 2{week, weekend}) e.g [3.5, 1.2]
#'      - [avg. work days in week, av. work days in weekend]
#'   3. weekdays vector (dim: 7) e.g. [0.5, 0.67, 0.2, ..., 0.0]
#'      - [prob to work in Mon., ..., p(Sunday)]
#'      - NOTE: this will require re-doing the whole data pipeline
#'
#'
#' What does this file take?
#' =========================
#' - pipeline function in `src/data-pipelines/working-model-pipeline.R`
#' - monthly working data in `data/processed/monthly-work-salary/`
#'   - data: [year, month, isoweek, weekend, hosp, func_type, prsn_id]
#'
#'
#' What does this file output?
#' ===========================
#' - Should output data contains:
#'   - year, PRSN_ID, estimated cluster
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

LOG_FILE <- sprintf("log/create-workdates-data-%s.log", Sys.Date())

log_info <- get_logger(name_ = "create-workdates-data", logfile_ = LOG_FILE, level_ = "INFO")
log_error <- get_logger(name_ = "create-workdates-data", logfile_ = LOG_FILE, level_ = "ERROR")



# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(lubridate)



# Functions ----------------------------------------------------------------
source("src/data-pipelines/working-model-pipeline.R")

# Main --------------------------------------------------------------------


TASK <- "OPDTE"

start_year <- 2020
end_year <- 2016

target_years <- start_year:end_year


for (year in target_years) {


  log_info(sprintf("Start to processing %s for year=%d", TASK, year))

  for (month in 1:12) {

    year_month <- sprintf("%d-%02d", year, month)

    log_info(sprintf("...processing for %s", year_month))


    if (fs::file_exists(sprintf("data/raw/workdates/year=%d/month=%02d", year, month))) {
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
        data_list <- lapply(target_files, create_work_date_dataset)
        log_info(sprintf("...finished loading all files for %s", year_month))

        df <- rbindlist(data_list, fill = T)
        # extract unique FUNC_DATE and PRSN_ID pair
        df <- distinct(df)


        output_folder <- fs::path(sprintf("data/raw/workdates/year=%d/month=%02d", year, month))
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

      } # end of finally
    ) # end of tryCatch
  } # end of month loop
} # end of year loop








# Testing -----------------------------------------------------------------

# tmp_files <- nhi_path("OPDTE", 2020, 1)
# 
# s <- Sys.time()
# tmp <- create_work_date_dataset(tmp_files[1])
# e <- Sys.time()
# print(e-s)
# 
# 
# tmp[, date := lubridate::ymd(FUNC_DATE)]
# tmp[, `:=`(
#   year = year(date),
#   month = month(date)
# )]







