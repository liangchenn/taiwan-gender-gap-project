#' README
#' ======
#' - Author: Liang-Cheng Chen
#' - created_at: 2024-06-30
#' - last_modified:
#'
#'
#' What does this file do?
#' =======================
#' This file extracts the annual info for doctors from OPDTE files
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
#' - doctor info data sets by year
#'




# Packages ------------------------------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)



# Setups --------------------------------------------------------------------------------------

# (1) working directory

WORKING_DIR_PATH <- fs::path("E:/H111235/liangcheng/gender-gap/")

if (fs::dir_exists(WORKING_DIR_PATH)) {
  setwd(WORKING_DIR_PATH)
  message(sprintf("Successfully set the cwd to %s", WORKING_DIR_PATH))
} else {
  message(sprintf("%s not exists, please check the directory path.", WORKING_DIR_PATH))
}


# (2) script logger

PIPELINE_NAME <- "doctor-info"

source("R/logger.R")

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")
log_error <- get_logger(name = PIPELINE_NAME, level = "ERROR")



# Functions -----------------------------------------------------------------------------------

find_opdte_files_by_year <- function(year) {

  DATA_FOLDER <- "..."

  roc_year <- fifelse(year > 1911, year - 1911, year)

  # only keep the western doctor data (w/ _10 suffix)
  file_pattern <- sprintf("OPDTE%d(\\d)+_10.parquet")

  target_files <- list.files(
    DATA_FOLDER,
    pattern = file_pattern,
    full.names = T
  )

  return(target_files)
}

#TODO: inspect any unnecessary part to reduce calculation time
#TODO: add mechanism to avoid errors from arrow schema inconsistency
process_single_year <- function(year) {

  # files
  target_files <- find_opdte_files_by_year(year)
  log_info(sprintf("......found %d files for year = %d", length(target_files), year))

  # main process
  target_data <- open_dataset(target_files) %>%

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

}







# Main ----------------------------------------------------------------------------------------

# run the pipeline

OVERRIDE <- FALSE # whether to override existing results

start_year <- 2020
end_year <- 2000


log_info("Program starts!")
for (year in start_year:end_year) {

  # output destination
  output_dir <- fs::path("")
  output_filepath <- file.path(output_dir, sprintf("doctor-info-data-%d.parquet", year))


  # early skipping logic
  # e.g.
  if (!OVERRIDE) {
    if (fs::file_exists(output_filepath)) {
      log_info("Year {year} data already existed, skip to next year.")
      next
    }
  }

  # Main pipeline w/ error handling
  tryCatch(
    {
      # main process logic
      log_info("...start to process data for year={year}")
      result_data <- process_single_year(year)
      log_info("...finished process for year={year}")

      log_info("...saving result to {output_filepath}")
      arrow::write_parquet(result_data, output_filepath)
      log_info("...done")

    }, error = function(err) {

      # error handling logic
      log_error("...error occurred when dealing with {year} data")
      log_error(err)


    }, finally = {
      # final execution logic
      # program will always execute this block, good for releasing memory or resources
      if (exists("result_data")) {
        rm(result_data); gc()
      }

    } # end of finally
  ) # end of try-catch
} # end of year for loop








# Testing -------------------------------------------------------------------------------------





