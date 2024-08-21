#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-06-28
#' - last_modified_at: 
#'    - 
#'
#'
#' What does this file do?
#' =======================
#' - We want to know if Male/Female doctors behave differently in aspect of ICD codes
#' - Calculate annual ICD code distribution (how many unique codes being choose) by doctors
#'
#' What does this file take?
#' =========================
#' - OPDTE data with only western doctors
#' 
#'
#' What does this file output?
#' ======================================
#' - annual ICD distribution data in `data/processed/icd-distribution/`



# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)



# Setups ------------------------------------------------------------------

PIPELINE_NAME <- "icd-distribution"

# logger
source("R/logger.R")

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")
log_error <- get_logger(name = PIPELINE_NAME, level = "ERROR")




# Functions ---------------------------------------------------------------

find_nhi_opdte_file <- function(year) {
  
  roc_year <- fifelse(year > 1911, year - 1911, year)
  
  DATA_FOLDER <- "E:/H111235/data/PARQUET"
  
  target_files <- list.files(
    DATA_FOLDER,
    # keep only western doctor data
    pattern = sprintf("OPDTE%d(\\d)*_10_0.parquet", roc_year),
    full.names = T
  )
  
  return(target_files)
}



process_single_year <- function(year) {
  
  
  data_files <- find_nhi_opdte_file(year)
  
  log_info(sprintf("......found %d files for year %d", length(data_files), year))
  
  log_info("......starts to process")
  
  data_files <- find_nhi_opdte_file(2020)
  
  
  s <- proc.time()
  target_data <- open_dataset(data_files) %>%
    rename_with(toupper) %>%
    select(FUNC_DATE, PRSN_ID, ICD9CM_1) %>%
    mutate(
      year = as.character(FUNC_DATE) |> substr(1, 4) |> as.integer(),
      month = as.character(FUNC_DATE) |> substr(5, 6) |> as.integer()
    ) %>%
    group_by(year, month, PRSN_ID) %>%
    summarise(
      total_icds = n(),
      unique_icds = n_distinct(ICD9CM_1)
    ) %>%
    collect()
  e <- proc.time()
  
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
  output_dir <- fs::path("data/processed/icd-distribution")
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











# Testing -----------------------------------------------------------------



# 
# 
# data_files <- find_nhi_opdte_file(2020)
# 
# 
# s <- Sys.time()
# target_data <- open_dataset(data_files) %>%
#   rename_with(toupper) %>%
#   select(FUNC_DATE, PRSN_ID, ICD9CM_1) %>%
#   mutate(
#     year = as.character(FUNC_DATE) |> substr(1, 4) |> as.integer(),
#     month = as.character(FUNC_DATE) |> substr(5, 6) |> as.integer()
#   ) %>%
#   group_by(year, month, PRSN_ID) %>%
#   summarise(
#     total_icds = n(),
#     unique_icds = n_distinct(ICD9CM_1)
#   ) %>%
#   collect()
# e <- Sys.time()
# 
# print(e - s)
# 
# 
# arrow::write_parquet(target_data, "data/processed/icd-distribution/data-2020.parquet")







