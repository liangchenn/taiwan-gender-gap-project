#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-05-2
#' - last_modified_at: 2024-05-29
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

create_estimation_dataset <- function(target_year, target_month) {

  WAGE_CAP <- 182000

  # files were stored with western yyyy format, convert ROC year to western format
  target_year <- fifelse(target_year <= 1800, target_year + 1911, target_year)

  opdte_inter_file <- sprintf("data/raw/OPDTE/year=%d/month=%02d/part-0.parquet", target_year, target_month)
  enrollment_inter_file <- sprintf("data/raw/ENROL/year=%d/month=%02d/part-0.parquet", target_year, target_month)


  # open data: first filter for current year-month, estimated to lose 5-10% of entries
  opdte_data <- arrow::open_dataset(opdte_inter_file) %>%
    filter(year == target_year, month == target_month) %>%
    collect() %>%
    # around ~0.04% of doctors have records in both general western and dental or traditional med fields
    # currently drop these samples, keep only one-field doctors
    group_by(year, month, isoweek, is_weekend, HOSP_ID, FUNC_TYPE, PRSN_ID) %>%
    mutate(valid_counts = n()) %>%
    filter(valid_counts == 1) %>%
    data.table()

  # since filter within groupby summarization is not possible under arrow's acero operation
  # collect the data first, and do the summarization using data.table for performance
  opdte_group_data <- opdte_data[
    , .(
      # general metrics
      n_visits = sum(n_visits, na.rm = T),
      total_dots = sum(total_dots, na.rm = T),
      total_partial_dots = sum(total_partial_dots, na.rm = T),
      # working-related metrics
      n_work_days = sum(n_work_days, na.rm = T),
      n_weekend_work_days = sum(n_work_days[is_weekend == 1], na.rm = T),
      n_work_weeks = n_distinct(isoweek),
      n_weekend_work_weeks = n_distinct(isoweek[is_weekend == 1])
    ),
    by = .(year, month, HOSP_ID, FUNC_TYPE, PRSN_ID)
  ]

  # enrollment data to extract gender,  salary
  enroll_data <- arrow::open_dataset(enrollment_inter_file) %>%
    filter(year == year, month == month) %>%
    mutate(
      salary = ID1_AMT,
      is_wage_capped = ifelse(ID1_AMT == WAGE_CAP, 1, 0)
    ) %>%
    collect() %>%
    data.table()

  # merge data

  target_data <- merge.data.table(
    opdte_group_data, enroll_data,
    by = c("year", "month", "PRSN_ID"),
    all.x = T, all.y = F
  )

  return(target_data)
}



# Main --------------------------------------------------------------------


start_year <- 2020
end_year <- 2016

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

# 
# s <- Sys.time()
# tmp <- create_estimation_dataset(2020, 1)
# e <- Sys.time()
# print(e-s)
# 
# 
# validate_df <- tmp[
#   , .(.N), by = .(year, month, HOSP_ID, FUNC_TYPE, PRSN_ID)
# ]
# 
# validate_df[N != 1]
# 
# 
