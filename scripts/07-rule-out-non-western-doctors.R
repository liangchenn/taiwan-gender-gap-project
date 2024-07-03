#' @README:
#' =======
#' - author: Liang-Cheng
#' - created_at: 2024-06-18
#' - last_modified_at:
#'
#' What does this file do?
#' =======================
#' - This file extracts the PRSN_ID of non western doctors (dentists, Chinese Medicine)
#'
#' What does this file take?
#' =========================
#' - OPDTE files with suffix _20, _30
#'
#' What does this file output?
#' ======================================
#' - doctor filter files in `data/processed/doctor-filter/`
#'


# Setups ------------------------------------------------------------------

rm(list = ls()); gc()

# (1) working directory

# WORKING_DIR_PATH <- fs::path("E:/H111235/liangcheng/gender-gap/")
#
# if (fs::dir_exists(WORKING_DIR_PATH)) {
#   setwd(WORKING_DIR_PATH)
#   message(sprintf("Successfully set the cwd to %s", WORKING_DIR_PATH))
# } else {
#   message(sprintf("%s not exists, please check the directory path.", WORKING_DIR_PATH))
# }

setwd(here::here())


# (2) pipeline name

PIPELINE_NAME <- "doctor-filtering"


# (3) pipeline logger

source("R/logger.R") # or change to the logger.R path

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")
log_error <- get_logger(name = PIPELINE_NAME, level = "ERROR")

# log_info("This is a testing log from {PIPELINE_NAME} script.")



# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(lubridate)



# Functions -----------------------------------------------------------------------------------

# (1) path: # this loads nhi_path() function for OPDTE filepaths
source("src/nhi-path.R")


# (2) process single file
process_single_file <- function(filepath) {
  
  results <- arrow::open_dataset(filepath) %>%
    select(PRSN_ID) %>%
    distinct() %>%
    collect()
  
  return(results)
}


# (3) main pipeline logic
pipeline_function <- function(year) {
  
  all_files <- c()
  for (month in 1:12) {
    
    files <- nhi_path("OPDTE", year, month)
    files <- files[stri_detect_regex(files, "[23]0_0")]
    all_files <- append(all_files, files)
    
  }
  
  log_info(sprintf("find %d files for %d", length(all_files), year))
  
  data_list <- lapply(all_files, process_single_file)
  person_id_df <- rbindlist(data_list) |> as.data.table()
  person_id_df[, year := year]
  
  return(person_id_df)
}





# Main ----------------------------------------------------------------------------------------






# run the pipeline

OVERRIDE <- FALSE # whether to override existing results


start_year <- 2020
end_year <- 2000


log_info("Program starts!")
for (year in start_year:end_year) {
  
  # dest file
  output_dir <- "data/processed/doctors-filter"
  if (!fs::dir_exists(output_dir)) {fs::dir_create(output_dir)}
  
  output_filepath <- sprintf("%s/non-western-%d.parquet", output_dir, year)
  
  # early skipping logic
  # e.g.
  if (!OVERRIDE) {
    if (fs::file_exists(output_filepath)) {
      next
    }
  }
  
  # Main pipeline w/ error handling
  tryCatch(
    {
      # main process logic
      log_info("...start to process data for year={year}")
      result_df <- pipeline_function(year)
      log_info("...finished process for year={year}")
      
      
      log_info("...saving {year} result to {output_filepath}")
      arrow::write_parquet(result_df, output_filepath)
      log_info("...done")
      
      
    }, error = function(err) {
      
      # error handling logic
      log_error("...error occurred when dealing with {year} data")
      log_error(err)
      
      
      
      
    }, finally = {
      # final execution logic
      # program will always execute this block, good for releasing memory or resources
      if (exists("result_df")) {
        rm(result_df); gc()
      }
      
      
      
      
    } # end of finally
  ) # end of try-catch
} # end of year for loop






# Testing -----------------------------------------------------------------

# files <- nhi_path("OPDTE", 2020, 1)
# files[stri_detect_regex(files, "[23]0_0")]
# 
# 
# 
# 
# all_files <- c()
# for (year in 2020:2000) {
#   for (month in 1:12) {
#     
#     files <- nhi_path("OPDTE", year, month)
#     files <- files[stri_detect_regex(files, "[23]0_0")]
#     
#     all_files <- append(all_files, files)
#     
#     
#   }
# }
# 
# 
# data_list <- lapply(all_files, process_single_file)
# 
# 
# tmp <- process_single_file(all_files[1])
# 
# s <- proc.time()
# tmpp <- pipeline_function(2020)
# e <- proc.time()
# print(e - s)