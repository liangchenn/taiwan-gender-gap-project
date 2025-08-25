#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-08-14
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
#' - Processed annual data for estimation in data/processed/annual-estimation/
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

PIPELINE_NAME <- "create-estimation-data"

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


get_enrol_file_by_year <- function(year) {
  
  filepath <- sprintf("data/raw/ENROL/annual/data-%d.parquet", year)
  
  return(filepath)
}



process_opdte_by_year <- function(target_year) {
  
  opdte_file <- get_opdte_file_by_year(target_year)
  
  opdte_data <- arrow::open_dataset(opdte_file) |>
    mutate(
      # convert date string to date object to calculate date-related metrics
      date = lubridate::ymd(FUNC_DATE)
    ) |>
    mutate(
      wday = wday(date, week_start = 1),
      isoweek = isoweek(date)
    ) |>
    mutate(
      is_weekend = ifelse(wday %in% 6:7, 1, 0)
    ) |>
    group_by(
      year, month, PRSN_ID, FUNC_TYPE, HOSP_ID
    ) |>
    summarise(
      # general metrics
      n_visits = sum(n_visits, na.rm = T),
      total_dots = sum(total_dots, na.rm = T),
      total_partial_dots = sum(total_partial_dots, na.rm = T),
      # working-related metrics
      n_work_days = n_distinct(FUNC_DATE),
      n_weekend_work_days = sum(is_weekend, na.rm = T),
      n_work_weeks = n_distinct(isoweek)
    ) |>
    collect()
  
  return(opdte_data)
}


process_enrol_by_year <- function(target_year) {
  
  # wage cap
  WAGE_CAP <- 182000
  
  # files
  enrol_files <- get_enrol_file_by_year(target_year)
  
  # data
  enrol_data <- open_dataset(enrol_files) |>
    mutate(
      age = year(current_year) - year(birth_year)
    ) |>
    mutate(
      is_wage_caped = ifelse(ID1_AMT == 182000, 1, 0)
    ) |>
    mutate(
      is_male = ifelse(ID_S == 1, 1, 0)
    ) |>
    collect()
  
  return(enrol_data)
}

process_single_year <- function(target_year) {
  
  log_info(sprintf("Start to process year=%d data", target_year))
  
  log_info("...processing OPDTE data")
  opdte_data <- process_opdte_by_year(target_year)
  
  log_info("...processing enrol data")
  enrol_data <- process_enrol_by_year(target_year)
  
  log_info("...fetching main func type info")
  main_func_type_file <- sprintf("data/processed/main-func-type/data-%d.parquet", target_year)
  main_func_type_data <- open_dataset(main_func_type_file) |>
    select(
      year, month, PRSN_ID, FUNC_TYPE, HOSP_ID 
    ) |>
    distinct() |>
    collect()
  
  # merging info
  log_info("...merging data sets")
  
  merged_data <- opdte_data |>
    # keep only main func type at monthly level
    inner_join(main_func_type_data, by = c('year', 'month', 'PRSN_ID', 'FUNC_TYPE', 'HOSP_ID')) |>
    # merge salary and age info from enrollment data
    inner_join(enrol_data, by = c('year', 'month', 'PRSN_ID'))
  
  # user loss
  total_doctors <- opdte_data |> summarise(value = n_distinct(PRSN_ID))
  remain_doctors <- merged_data |> summarise(value = n_distinct(PRSN_ID))
  
  ratio <- remain_doctors$value / total_doctors$value
  log_info(sprintf("......The remain doctors ratio = %.3f", ratio))
  
  
  return(collect(merged_data))
}





# Main --------------------------------------------------------------------

OVERWRITE = TRUE

start_year <- 2020
end_year <- 2000

years <- start_year:end_year

for (year in years) {

  log_info(sprintf("Start for year: %d", year))

    
  # format output file destination
  output_folder <- "data/processed/annual-estimation"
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
      target_df <- process_single_year(year)

      log_info("...finished merging")
      log_info("...saving data")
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
} # end of year loop









# Testing -----------------------------------------------------------------


# test_df <- open_dataset(get_opdte_file_by_year(2020)) |>
#   mutate(
#     date = lubridate::ymd(FUNC_DATE)
#   ) |>
#   mutate(
#     wday = wday(date, week_start = 1),
#     isoweek = isoweek(date)
#   ) |>
#   mutate(
#     is_weekend = ifelse(wday %in% 6:7, 1, 0)
#   ) |>
#   head(100) |>
#   collect()

# s <- Sys.time()
# tmp <- process_opdte_by_year(2020)
# e <- Sys.time()
# print(e - s)
# 
# s <- Sys.time()
# tmp <- process_single_year(2020)
# e <- Sys.time()
# print(e - s)


