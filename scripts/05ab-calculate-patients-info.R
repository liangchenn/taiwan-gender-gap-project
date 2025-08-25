#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-10-14
#' - last_modified_at:
#'
#'
#' What does this file do?
#' =======================
#' - This script appends the patients' age, gender info into the original
#' - The processed data will be stored at data/processed/patients-full-info/
#' - The next step will be to aggregate the avg. age, gender at monthly level for each PRSN_ID
#' 
#' What does this file take?
#' =========================
#' - ENROL
#' - `data/processed/patients-info/data-YYYY.parquet`
#'
#'
#' What does this file output?
#' ======================================
#' - `data/processed/patients-full-info/data-YYYY.parquet`
#'

# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)



# Setups ------------------------------------------------------------------

PIPELINE_NAME <- "patients-age-gender"

# logger
source("R/logger.R")

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")
log_error <- get_logger(name = PIPELINE_NAME, level = "ERROR")




# Functions ---------------------------------------------------------------

find_patient_file_by_year <- function(year) {
  
  DATA_FOLDER <- "data/processed/patients-info/"
  target_files <- list.files(DATA_FOLDER, pattern = sprintf("data-%d.parquet", year), full.names = T)
  
  
  return(target_files)
}


find_nhi_enrol_file_by_year <- function(year, month) {
  
  roc_year <- fifelse(year > 1911, year - 1911, year)
  
  DATA_FOLDER <- "E:/H111235/data/PARQUET"
  
  target_files <- list.files(
    DATA_FOLDER,
    pattern = sprintf("ENROL%d(.*).parquet", roc_year),
    full.names = T
  )
  
  return(target_files[12])
}


process_single_year <- function(target_year) {
  
  s <- Sys.time()
  data_files <- find_patient_file_by_year(target_year)
  enrol_files <- find_nhi_enrol_file_by_year(target_year)
  
  
  log_info(sprintf("......found %d files for year %d", length(data_files), target_year))
  
  log_info("......starts to process")
  
  
  # MAIN
  s <- Sys.time()
  
  # patient info data
  log_info("......opening patient info data")
  target_data <- open_dataset(data_files)
  
  # enrol info
  log_info("......opening patient enrol data")
  enrol_data <- open_dataset(enrol_files)|>
    rename_with(toupper) |>
    # filter(ID_STATUS == 1) |>
    select(ID, ID_S, ID_BIRTHYM) |>
    distinct() |>
    mutate(
      ID_is_male = ifelse(ID_S == 1, 1, 0),
      ID_is_not_male = ifelse(ID_S != 1, 1, 0),
      ID_birth_year = substr(as.character(ID_BIRTHYM), 1, 4) |> as.integer()
    )
  
  # merging
  log_info("......merging data")
  target_data <- target_data |>
    left_join(enrol_data, by = c("ID")) |>
    collect() |>
    mutate(age = year - ID_birth_year)
  e <- Sys.time()
  
  sprintf("......time elapsed: %.3f secs", e - s) |> log_info()
  
  return(target_data)
}



# Main --------------------------------------------------------------------


# run the pipeline

OVERRIDE <- FALSE # whether to override existing results


start_year <- 2020
end_year <- 2000


log_info("Program starts!")
for (year in start_year:end_year) {
  
  # output destination
  output_dir <- fs::path("data/processed/patients-full-info")
  output_file <- file.path(output_dir, sprintf("data-%d.parquet", year))
  
  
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
      log_info("...start to process data for year={year}")
      result_data <- process_single_year(year)
      log_info("...finished process for year={year}")
      
      log_info("...saving result to {output_file}")
      arrow::write_parquet(result_data, output_file)
      log_info("...done!")
      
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



# Post-processing ---------------------------------------------------------
# 
# target_files <- "data/processed/patients-full-info/" |> list.files(pattern = "*.parquet", full.names = T)
# 
# 
# tmp <- open_dataset(target_files) |> head() |> collect()








# Testing -----------------------------------------------------------------

# test_data <- process_single_year(2020)
