#' README
#' ======
#' - author: Liang-Cheng Chen
#' - date: 2024-08-14
#' - modified_at:
#'    - 2024-09-11: keep `ID1_IDENT` column to filter out the employers
#' 
#' What does this file do?
#' =======================
#' - Combine monthly enrollment data to year level
#' 
#' 
#' What does this file take?
#' =========================
#' - Raw Data: ENROL[89-109; 2000-2020] at `data/raw/ENROL`
#' 
#' 
#' What does this file output?
#' ===========================
#' - annual data `data/raw/ENROL/annual/data-yyyy.parquet`
#' 

# Setups ------------------------------------------------------------------

# (1) working directory

WORKING_DIR_PATH <- fs::path("E:/H111235/liangcheng/gender-gap-new/")

if (fs::dir_exists(WORKING_DIR_PATH)) {
  setwd(WORKING_DIR_PATH)
  message(sprintf("Successfully set the cwd to %s", WORKING_DIR_PATH))
} else {
  message(sprintf("%s not exists, please check the directory path.", WORKING_DIR_PATH))
}
# print(here::here())
# setwd(here::here())



# (2) script logger

source("R/logger.R")

PIPELINE_NAME <- "enrol-month-to-year"

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")
log_error <- get_logger(name = PIPELINE_NAME, level = "ERROR")


# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)


# Work Black List
WORK_BLACKLIST <- c("13N", "21", "31Q", "31R", "40", "40U", "41", "42", "43V", "43W", "43X", "51", "52", "61", "62", "62S", "62T", "U")




# Functions ---------------------------------------------------------------

get_enrol_file_by_year <- function(year) {
  
  DATA_FOLDER <- sprintf("data/raw/ENROL/year=%d/", year)
  
  filepaths <- list.files(DATA_FOLDER, pattern = '*.parquet', full.names = T)
  
  return(filepaths)
}


process_single_year <- function(target_year) {


  # get file
  enrol_files <- get_enrol_file_by_year(target_year)
  
  # bind monthly data and select necessary columns
  target_data <- arrow::open_dataset(enrol_files) |>
    select(
      year, month, ID, PRSN_ID, ID_S, ID_ROC, ID_STATUS, ID1_IDENT,
      ID1_AMT, current_year, birth_year
    ) |>
    mutate(is_employee = ifelse(ID1_IDENT %in% WORK_BLACKLIST, 1, 0)) |>
    collect() |>
    as.data.table()
  
  return(target_data)
}


# Main --------------------------------------------------------------------


# run the pipeline

OVERRIDE <- FALSE # whether to override existing results


start_year <- 2020
end_year <- 2000


log_info("Program starts!")
for (year in start_year:end_year) {
  
  # dest file
  output_dir <- "data/raw/ENROL/annual/"
  if (!fs::dir_exists(output_dir)) {fs::dir_create(output_dir)}
  
  output_filepath <- sprintf("%s/data-%d.parquet", output_dir, year)
  
  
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
      
      result_data <- process_single_year(year)
      
      log_info("...finished process for year={year}")
      
      log_info("...saving {year} data to {output_filepath}")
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





# Testing -----------------------------------------------------------------

# 
# anyDuplicated(tmp |> select(ID, year, month))
# 
# s <- Sys.time()
# tmpp <- process_single_year(2020)
# e <- Sys.time()
# 
# 




