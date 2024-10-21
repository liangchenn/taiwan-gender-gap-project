#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-08-21
#' - last_modified_at:
#'   - 2024-10-14: fix the typo in `process_single_year_month` function
#'
#'
#' What does this file do?
#' =======================
#' - This script merges the patients info and calculates average patients' metric for a PRSN_ID
#'
#' What does this file take?
#' =========================
#' - OPDTE patients info data in `data/processed/patients-info/data-YYYY.parquet`
#'
#'
#' What does this file output?
#' ======================================
#' - `data/processed/doctor-patients/data-YYYY.parquet`
#'


# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)



# Setups ------------------------------------------------------------------

PIPELINE_NAME <- "doctor-patients"

# logger
source("R/logger.R")

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")
log_error <- get_logger(name = PIPELINE_NAME, level = "ERROR")




# Functions ---------------------------------------------------------------

find_nhi_opdte_file <- function(year) {
  
  roc_year <- fifelse(year > 1911, year - 1911, year)
  
  DATA_FOLDER <- "E:/H111235/data/PARQUET"
  log_info("......finding OPDTE files for year={year}")
  target_files <- list.files(
    DATA_FOLDER,
    # keep only western doctor data
    pattern = sprintf("OPDTE%d(\\d)*_10_0.parquet", roc_year),
    full.names = T
  )
  
  return(target_files)
}

find_patient_info_file <- function(year) {
  
  prev_year <- year - 1
  
  DATA_FOLDER <- "E:/H111235/liangcheng/gender-gap-new/data/processed/patients-info/"
  log_info("......finding patient info file for year = {year}")
  target_files <- list.files(
    DATA_FOLDER,
    # keep only western doctor data
    pattern = sprintf("data-%d", prev_year),
    full.names = T
  )
  
  return(target_files)
}


process_single_year_month <- function(target_year, target_month) {
  
  log_info("......finding files")
  opdte_files <- find_nhi_opdte_file(target_year)
  
  log_info("......loading doctor data from OPDTE")
  doctor_data <- open_dataset(opdte_files[target_month]) |>
    rename_with(toupper) |>
    select(FUNC_DATE, PRSN_ID, ID) |>
    mutate(
      year = substr(as.character(FUNC_DATE), 1, 4) |> as.integer(),
      month = substr(as.character(FUNC_DATE), 5, 6) |> as.integer()
    ) |>
    filter(year == target_year, month == target_month) |>
    select(year, month, PRSN_ID, ID) |>
    distinct()
  
  log_info("......loading patient data")
  patient_data <- open_dataset(find_patient_info_file(target_year)) |>
    select(-year)
  
  
  log_info("......merging and summarising metrics")
  merged_data <- doctor_data |>
    left_join(patient_data, by = c("ID")) |>
    group_by(year, month, PRSN_ID) |>
    summarise(
      unique_patients = n_distinct(ID),
      avg_patients_past_total_dots = mean(total_dots, na.rm = T),
      avg_patients_past_total_visits = mean(total_visits, na.rm = T),
      avg_patients_past_unique_doctors = mean(unique_doctors, na.rm = T),
      avg_patients_past_unique_icds = mean(unique_icds, na.rm = T)
    )
  
  s <- Sys.time()
  result_data <- collect(merged_data)
  e <- Sys.time()
  
  log_info(sprintf("......finished in %.3f s", (e - s)))
  
  return(result_data)
}





# Main --------------------------------------------------------------------

# run the pipeline

OVERRIDE <- FALSE # whether to override existing results


start_year <- 2020
end_year <- 2000


log_info("Program starts!")
for (year in start_year:end_year) {
  
  log_info(sprintf("Start processing for year=%d", year))
  for (month in 1:12) {
    
    
    log_info(sprintf("...processing for month=%02d", month))
    
    # output destination
    output_dir <- fs::path(sprintf("data/processed/doctor-patients/year=%d", year))
    if (!fs::dir_exists(output_dir)) {fs::dir_create(output_dir)}
    output_file <- file.path(output_dir, sprintf("data-%02d.parquet", month))
    
    
    # early skipping logic
    # e.g.
    if (!OVERRIDE) {
      if (fs::file_exists(output_file)) {
        log_info("Year {year} data already exists, skip to next year")
        next
      }
    }
    
    
    # Main pipeline w/ error handling
    tryCatch(
      {
        # main process logic
        result_data <- process_single_year_month(year, month)

        log_info("...saving result to {output_file}")
        arrow::write_parquet(result_data, output_file)
        log_info("...done!")
        
      }, error = function(err) {
        
        # error handling logic
        log_error("...error occurred when dealing with {year}, {month} data")
        log_error(err)

      }, finally = {
        # final execution logic
        # program will always execute this block, good for releasing memory or resources
        if (exists("result_data")) {
          rm(result_data); gc()
        }
        
      } # end of finally
    ) # end of try-catch
    
    
  } # end of month for loop
} # end of year for loop



# Post-Processing ---------------------------------------------------------
rm(list = ls())
# merge all data into one
full_output_file <- "data/processed/doctor-patients/full-data-2000-2020.parquet"

data_files <- c()
for (y in 2000:2020) {
  files_ <- list.files(sprintf("data/processed/doctor-patients/year=%d/", y), pattern = "*.parquet", full.names = T)
  data_files <- c(data_files, files_)
}


result_data <- open_dataset(data_files) |>
  collect()

write_parquet(result_data, full_output_file)


# Testing -----------------------------------------------------------------

# opdte_files <- find_nhi_opdte_file(2020)
# 
# 
# 
# test_doctor_data <- open_dataset(opdte_files) |>
#   rename_with(toupper) |>
#   select(FUNC_DATE, PRSN_ID, ID) |>
#   mutate(
#     year = substr(as.character(FUNC_DATE), 1, 4) |> as.integer(),
#     month = substr(as.character(FUNC_DATE), 5, 6) |> as.integer()
#   ) |>
#   filter(year == 2020) |>
#   select(year, month, PRSN_ID, ID) |>
#   distinct()
# 
# # data_schema <- schema(
# #   year = int32(),
# #   ID = string(),
# #   total_dots = int64(),
# #   total_visits = int64(),
# #   unique_doctors = int64(),
# #   unique_icds = int64()
# # )
# 
# # test_patient_data <- open_dataset(find_patient_info_file(2020), schema = data_schema)
# test_patient_data <- open_dataset(find_patient_info_file(2020)) |>
#   select(-year)
# 
# 
# 
# merged_data <- doctor_data |>
#   left_join(test_patient_data, by = c("ID")) |>
#   group_by(year, month, PRSN_ID) |>
#   summarise(
#     unique_patients = n_distinct(ID),
#     avg_patients_past_total_dots = mean(total_dots, na.rm = T),
#     avg_patients_past_total_visits = mean(total_visits, na.rm = T),
#     avg_patients_past_unique_doctors = mean(unique_doctors, na.rm = T),
#     avg_patients_past_unique_icds = mean(unique_icds, na.rm = T)
#   )
# 
# 
# s <- Sys.time()
# res <- collect(merged_data)
# e <- Sys.time()
# 
# print(e - s)
# 
# 
# 
# merged_data <- test_doctor_data |>
#   left_join(test_patient_data, by = c("ID")) |>
#   head() |>
#   collect()
# 
# 
# tmpp <- process_single_year_month(2020, 1)
# 
# 
# 
# 
# 
# 
# head(test_patient_data) |> collect()
