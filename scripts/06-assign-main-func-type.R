#' @README:
#' =======
#' - author: Liang-Cheng Chen
#' - created_at: 2024-06-18
#' - last_modified_at:
#' 
#' 
#' What does this file do?
#' =======================
#' - Assign main func-type for each doctor
#'  - at monthly level? yes
#'  
#'  - NOTE: should this be under (PRSN_ID, HOSP_ID) level? no, should only under PRSN_ID level
#'    - meaning one doctor could have 2 main func types under different hospitals
#' 
#' 
#' What does this file take?
#' =========================
#' - annually-combined monthly work-salary data in `data/processed/yearly-work-salary/`
#' 
#' 
#' What does this file output?
#' ======================================
#' - data in `data/processed/yearly-main-func-type/data-{yyyy}.parquet`
#' 


# Setups ------------------------------------------------------------------

# (1) working directory

# WORKING_DIR_PATH <- fs::path("E:/H111235/liangcheng/gender-gap/")
# 
# if (fs::dir_exists(WORKING_DIR_PATH)) {
#   setwd(WORKING_DIR_PATH)
#   message(sprintf("Successfully set the cwd to %s", WORKING_DIR_PATH))
# } else {
#   message(sprintf("%s not exists, please check the directory path.", WORKING_DIR_PATH))
# }
print(here::here())
setwd(here::here())



# (2) script logger

source("R/logger.R")

log_info <- get_logger(name = "main-func-type", level = "INFO")
log_error <- get_logger(name = "main-func-type", level = "ERROR")


# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)





# Functions & Parameters --------------------------------------------------


process_single_file <- function(filepath) {
  
  # load data in aggregated format
  personal_df <- arrow::open_dataset(filepath) %>%
    group_by(year, month, PRSN_ID, HOSP_ID, FUNC_TYPE) %>%
    summarise(
      total_dots = sum(total_dots, na.rm = T),
      total_visits = sum(n_visits, na.rm = T)
    ) %>%
    collect() %>%
    as.data.table()
  
  # appending personal aggregation infos
  personal_df[
    , `:=`(
      personal_total_dots = sum(total_dots),
      personal_total_visits = sum(total_visits)
    )
    , by = .(year, month, PRSN_ID)
  ][
    , `:=`(
      total_dots_ratio = total_dots / personal_total_dots,
      total_visits_ratio = total_visits / personal_total_visits
    )
    , by = .(year, month, PRSN_ID)
  ]
  
  # keep the most (total_dots, total_visits) entry for each PRSN_ID in year, month
  setorder(personal_df, year, month, PRSN_ID, -total_dots, -total_visits)
  personal_unique_df <- personal_df[, .SD[1], by = .(year, month, PRSN_ID)]
  
  return(personal_unique_df)
}



# Main --------------------------------------------------------------------


# run the pipeline

OVERRIDE <- FALSE # whether to override existing results


start_year <- 2020
end_year <- 2000


log_info("Program starts!")
for (year in start_year:end_year) {
  
  # source files
  SOURCE_DATA_DIR <- "data/processed/yearly-work-salary/"
  filepath <- list.files(SOURCE_DATA_DIR, pattern = as.character(year), full.names = T)
  
  # dest file
  output_dir <- "data/processed/yearly-main-func-type/"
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
      
      result_data <- process_single_file(filepath)
      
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


