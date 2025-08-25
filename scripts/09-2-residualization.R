#' @README
#' ======
#' - Author: Liang-Cheng Chen
#' - created_at: 2025-01-13
#' - modified_at:
#'    - 2025-01-20: focus on raw merged data first
#'    - 2025-01-22: focus on residualization in scripts/09-2
#'    - 2025-02-06: add logic to filter for T_DOT > 0 case and replace log() residualization with regular one
#'   
#' 
#' What does this file do?
#' =======================
#' - Perform new residualization based on new note on 2025-01-13
#' 
#' - Calculate new metrics:
#'   1. dots
#'   2. cases
#'   3. case quality (predicted dots / cases)
#'   4. case performance (dots / predicted dots)
#'   
#' - Perform AKM model estimation
#' 
#' 
#' What does this file take?
#' =========================
#' - Raw Data: OPDTE[89-109], ENROL[89-109]
#' 
#' 
#' What does this file output?
#' ===========================
#' - save visit-level raw data to `data/visit-level-raw/{year}/{month}.parquet`
#' - save estimated data to `data/`


# Setups ------------------------------------------------------------------

PIPELINE_NAME <- "new-residual-and-decomp"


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

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")
log_error <- get_logger(name = PIPELINE_NAME, level = "ERROR")


# (3) arrow helper

source("src/arrow_helpers.R")


# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)
library(stringr)
library(fixest)


# Functions ----------------------------------------------------------------
find_monthly_raw_data <- function(target_year, target_month) {
  log_info(sprintf("...find file for %d-%02d", target_year, target_month))
  target_file <- sprintf("data/processed/raw-visit-level/year=%d/data-%02d.parquet", target_year, target_month)
  if (!fs::file_exists(target_file)) {
    stop(sprintf("file %s does not exist", target_file))
  }
  log_info("......loading")
  df <- arrow::open_dataset(target_file) |> filter(T_DOT > 0) |> collect() |> setDT()
  log_info("......done.")
  return(df)
}



add_residualized_metrics <- function(merged_df) {
  
  log_info("...appending patient agg. info")
  # merged_df[, pat_monthly_unique_ICDs := uniqueN(ICD9CM_1), by = .(ID)] # b/c this is already a monthly data
  merged_df[, pat_monthly_record_counts := .N, by = .(ID)]
  log_info("......done")
  #TODO: maybe we could add ICD severity level from R's package
  # drop NA
  # merged_df <- merged_df[!is.na(pat_is_not_male)]
  # regression FE model
  log_info("...residualizaing total dots variable")
  # regression model for residualize total dots
  basic_model <- feols(
    T_DOT ~ age + age**2 + pat_is_not_male + pat_monthly_record_counts + severity_index | ccs,
    data = merged_df
  )
  func_fe_model <- feols(
    T_DOT ~ age + age**2 + pat_is_not_male + pat_monthly_record_counts + severity_index | ccs + FUNC_TYPE,
    data = merged_df
  )
  log_info("......done")
  
  merged_df[, residual_dots := basic_model$residuals]
  merged_df[, predicted_dots := basic_model$fitted.values]
  merged_df[, func_residual_dots := func_fe_model$residuals]
  merged_df[, func_predicted_dots := func_fe_model$fitted.values]
  
  return(merged_df)
}


get_agg_data <- function(merged_df) {
  log_info("...aggregating residualized dots to agg metrics")
  group_df <- merged_df[
    , .(
      n_cases = .N,
      total_dots = sum(T_DOT, na.rm = T),
      total_predicted_dots = sum(predicted_dots, na.rm = T),
      total_residual_dots = sum(residual_dots, na.rm = T),
      total_func_predicted_dots = sum(func_predicted_dots, na.rm = T),
      total_func_residual_dots = sum(func_residual_dots, na.rm = T)
    )
    , by = .(year, month, HOSP_ID, FUNC_TYPE, PRSN_ID)
  ]
  
  log_info("...done")
  return(group_df)
}


# Main --------------------------------------------------------------------

# time scheduling
Sys.sleep(5 * 3600)

# run the pipeline

OVERRIDE <- FALSE # whether to override existing results


start_year <- 2020
end_year <- 2000


log_info("Program starts!")
for (year in start_year:end_year) {
  
  
  for (month in 1:12) {
    
    
    # log_info(sprintf("...processing for month=%02d", month))
    
    # output destination for raw visit level
    # output_dir_raw <- fs::path(sprintf("data/processed/raw-visit-level/year=%d", year))
    # if (!fs::dir_exists(output_dir_raw)) {fs::dir_create(output_dir_raw)}
    # output_file_raw <- file.path(output_dir_raw, sprintf("data-%02d.parquet", month))
    
    # output destination for agg results
    output_dir <- fs::path(sprintf("data/processed/new-decomp/year=%d", year))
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
        
        # 1. get raw visit level merged data
        merged_df <- find_monthly_raw_data(year, month)
        total_rows <- nrow(merged_df)
        
        add_residualized_metrics(merged_df)
        result_df <- get_agg_data(merged_df)
        
        log_info("...saving raw data to {output_file}")
        arrow::write_parquet(result_df, output_file)
        log_info("...done!")
        
        # 2. agg data
        # result_df <- get_agg_data(merged_df)
        # 
        # log_info("...saving result data to {output_file}")
        # arrow::write_parquet(result_df, output_file)
        # log_info("...done!")
        # 
      }, error = function(err) {
        
        # error handling logic
        log_error("...error occurred when dealing with {year}, {month} data")
        log_error(err)
        
      }, finally = {
        # final execution logic
        # program will always execute this block, good for releasing memory or resources
        if (exists("merged_df")) {
          rm(merged_df); gc()
        }
        if (exists("result_df")) {
          rm(result_df); gc()
        }
        
      } # end of finally
    ) # end of try-catch
    
    
  } # end of month for loop
} # end of year for loop




# Testing -----------------------------------------------------------------

# merged_df <- find_monthly_raw_data(2020, 5)
# 
# 
# s <- Sys.time()
# add_residualized_metrics(merged_df)
# e <- Sys.time()
# print(e - s)
# 
# 
# 
# s <- Sys.time()
# result_df <- get_agg_data(merged_df)
# e <- Sys.time()
# print(e - s)
# 
# 
# 
# 
# func_fe_model <- feols(
#   T_DOT ~ age + age**2 + pat_is_not_male + pat_monthly_record_counts + severity_index | ccs + FUNC_TYPE,
#   data = merged_df
# )
# 
# arr <- func_fe_model$fitted.values
# 
# table(arr >= 0) / length(arr)
