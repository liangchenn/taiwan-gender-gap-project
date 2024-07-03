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
#' - Previously in analysis/01-analyze-annual-salary-gap, we use:
#'    - pooled samples
#'    - restricted samples to only one HOSP, one FUNC_TYPE case
#'    
#' - Now, we defined main func type with scripts/06-assign-main-func-type.R
#' - Combine this with original estimation data and rule out the non-western doctors
#'
#'
#' What does this file take?
#' =========================
#' - 1. Filter for western data with doctor filter `data/processed/doctor-filter/`
#'    - the IDs in the files are non-western doctors
#'    
#' - 2. Keep only main (HOSP_ID, FUNC_TYPE) for each doctor
#' 
#' 
#'
#' What does this file output?
#' ======================================
#' - annual estimation data in `data/processed/yearly-work-salary-western-main-func/`


rm(list = ls()); gc()

# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)



# Setups ------------------------------------------------------------------

PIPELINE_NAME <- "Western-Main-Func"

# pipeline logger

source("R/logger.R") # or change to the logger.R path

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")
log_error <- get_logger(name = PIPELINE_NAME, level = "ERROR")

# log_info("This is a testing log from {PIPELINE_NAME} script.")




# Functions ---------------------------------------------------------------


process_single_year_data <- function(year) {
  
  # load data sets
  estimation_file <- list.files("data/processed/yearly-work-salary", pattern = as.character(year), full.names = T)
  doctor_filter_file <- list.files("data/processed/doctors-filter", pattern = as.character(year), full.names = T)
  doctor_main_func_file <- list.files("data/processed/yearly-main-func-type", pattern = as.character(year), full.names = T)
  
  estimation_data <- arrow::open_dataset(estimation_file)
  
  doctor_filter <- arrow::open_dataset(doctor_filter_file)
  
  doctor_main_func_data <- arrow::open_dataset(doctor_main_func_file) %>%
    select(
      year, month, PRSN_ID, HOSP_ID, FUNC_TYPE
    )
  
  
  # filter for western doctor and keep only main (HOSP, FUNC_TYPE) for doctor in a year
  # TODO: figure out is assigning main func type within a year is a good assumption
  merged_data <- estimation_data %>%
    
    # filter out non-western doctor IDs' entries
    anti_join(doctor_filter, by = c("PRSN_ID")) %>%
    
    # keep only the annual MAIN (HOSP_ID, FUNC_TYPE) for each doctor (PRSN_ID)
    inner_join(doctor_main_func_data, by = c("year", "month", "PRSN_ID", "HOSP_ID", "FUNC_TYPE")) %>%
    collect()
  
  
  return(merged_data)
}




# Main --------------------------------------------------------------------



# run the pipeline

OVERRIDE <- FALSE # whether to override existing results


start_year <- 2020
end_year <- 2000


log_info("Program starts!")
for (year in start_year:end_year) {
  
  output_dir <- fs::path("E:/H111235/liangcheng/gender-gap/data/processed/yearly-work-salary-western-main-func")
  
  output_filename <- file.path(output_dir, sprintf("estimation-%d.parquet", year))
  
  
  # early skipping logic
  # e.g.
  if (!OVERRIDE) {
    if (fs::file_exists(output_filename)) {
      log_info("result data for year={year} already exist, skip to next year.")
      next
    }
  }
  
  # Main pipeline w/ error handling
  tryCatch(
    {
      # main process logic
      log_info("...start to process data for year={year}")
      
      result_data <- process_single_year_data(year)
      
      log_info("...finished process for year={year}")
      
      log_info("...saving results to {output_filename}")
      arrow::write_parquet(result_data, output_filename)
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


# (1) 試用一年份資料來對對看
# 
# test_annual_df <- arrow::open_dataset("data/processed/yearly-work-salary/data-2020.parquet")
# test_annual_df %>% count() %>% collect()
# 
# doctor_filter <- arrow::open_dataset("data/processed/doctors-filter/non-western-2020.parquet")
# 
# doctor_main_func_data <- arrow::open_dataset("data/processed/yearly-main-func-type/data-2020.parquet") %>%
#   select(
#     year, month, PRSN_ID, HOSP_ID, FUNC_TYPE
#   )
# 
# 
# 
# merged_df <- test_annual_df %>%
#   inner_join(doctor_main_func_data, by = c("year", "month", "PRSN_ID", "HOSP_ID", "FUNC_TYPE")) %>%
#   anti_join(doctor_filter, by = c("PRSN_ID")) %>%
#   collect()
# 
# # validating
# uniqueN(merged_df$PRSN_ID) # PRSN_ID after dedup for main HOSP, FUNC_TYPE
# test_annual_df %>% anti_join(doctor_filter, by = c("PRSN_ID")) %>% summarise(n_distinct(PRSN_ID)) %>% collect() # original
# 
# 



# 
# tmp <- process_single_year_data(2020)
# all.equal(tmp, merged_df)






