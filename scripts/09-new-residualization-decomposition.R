#' @README
#' ======
#' - Author: Liang-Cheng Chen
#' - created_at: 2025-01-13
#' - modified_at:
#'    - 2025-01-20: focus on raw merged data first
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
#' 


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

find_opdte_file_by_year <- function(year) {
  
  # data location
  DATA_FOLDER <- "E:/H111235/data/PARQUET/"
  
  # year conversion
  roc_year <- fifelse(year < 1911, year, year - 1911)
  
  # file pattern
  file_pattern <- sprintf("OPDTE%d", roc_year)
  
  # path for western doctor
  opdte_files <- list.files(DATA_FOLDER, pattern = file_pattern, full.names = T)
  opdte_files <- opdte_files[str_detect(opdte_files, pattern = "10_0.parquet")]
  
  return(opdte_files)
}


find_enrol_file_by_year <- function(year) {
  
  # data location
  DATA_FOLDER <- "E:/H111235/data/PARQUET/"
  
  # year conversion
  roc_year <- fifelse(year < 1911, year, year - 1911)
  
  # file pattern
  file_pattern <- sprintf("ENROL%d", roc_year)
  
  # path for western doctor
  enrol_files <- list.files(DATA_FOLDER, pattern = file_pattern, full.names = T)
  
  return(enrol_files)
}


get_merged_data <- function(target_year, target_month) {
  
  # handle the data search window for later reported cases
  OPDTE_MONTH_WINDOW = 1
  MONTH_START <- (target_month - OPDTE_MONTH_WINDOW)
  MONTH_END <- (target_month + OPDTE_MONTH_WINDOW)
  if (target_month - OPDTE_MONTH_WINDOW <= 0) {
    MONTH_START <- target_month
  }
  if (target_month + OPDTE_MONTH_WINDOW > 12) {
    MONTH_END <- target_month
  }
  
  log_info(sprintf("Start to process %d-%02d data", target_year, target_month))
  
  
  # 1. DATA
  # data files
  log_info("...fetching OPDTE and ENROL files")
  opdte_file <- find_opdte_file_by_year(target_year)[MONTH_START:MONTH_END]
  enrol_file <- find_enrol_file_by_year(target_year)[target_month]
  
  
  # load datasets
  log_info(sprintf("......openning doctors' monthly main-func-type data for target_year=%d", target_year))
  MAIN_FUNC_TYPE_DATA_FILE <- sprintf("data/processed/main-func-type/data-%d.parquet", target_year)
  main_type_dataset <- open_dataset(MAIN_FUNC_TYPE_DATA_FILE) |>
    select(year, month, PRSN_ID, FUNC_TYPE, HOSP_ID) |>
    distinct()
  
  # icd severity
  ICD_SEVERITY_DATA_FILE <- "data/processed/ICD-CCI-severity.parquet"
  icd_severity_dataset <- open_dataset(ICD_SEVERITY_DATA_FILE) |>
    select(ICD, severity_index) |>
    rename(ICD9CM_1 = ICD) |>
    distinct()
  
  # icd CCS category
  ICD_CCS_DATA_FILE <- "data/processed/icd-ccs-category.parquet"
  icd_ccs_dataset <- open_dataset(ICD_CCS_DATA_FILE) |>
    select(ICD9CM_1, ccs) |>
    distinct()
  
  log_info("......openning main OPDTE data")
  opdte_dataset <- open_dataset_fix_sch(opdte_file) |>
    rename_with(toupper) |>
    select(FUNC_DATE, HOSP_ID, FUNC_TYPE, ID, PRSN_ID, ICD9CM_1, T_DOT) |>
    mutate(
      # year = target_year,
      # month = target_month
      #TODO: check if we want to use exact year month
      year=substr(as.character(FUNC_DATE), 1, 4) |> as.integer(),
      month=substr(as.character(FUNC_DATE), 5, 6) |> as.integer()
    ) |>
    filter(year == target_year, month == target_month) |>
    distinct()
  
  log_info("......openning main ENROL data")
  enrol_dataset <- open_dataset(enrol_file) |>
    rename_with(toupper) |>
    filter(ID_STATUS == 1) |>
    select(ID, ID_S, ID_BIRTHYM) |>
    distinct()
  
  
  # merge data sets for patients
  log_info("...merging datasets")
  # s <- Sys.time()
  merged_df <- opdte_dataset |>
    # keep only main func type records for doctors' patients
    # FIX: 2024-11-18 should add HOSP_ID to merge cols
    inner_join(main_type_dataset, by = c("year", "month", "PRSN_ID", "FUNC_TYPE", "HOSP_ID")) |>
    # merge patients info
    left_join(enrol_dataset, by = c("ID")) |>
    # merge with ICD severity info
    left_join(icd_severity_dataset, by = c("ICD9CM_1")) |>
    mutate(severity_index = ifelse(is.na(severity_index), 0, severity_index)) |> # fill na, otherwise regression model would have inconsistent nrows to data
    # merge with ICD CCS info
    left_join(icd_ccs_dataset, by = c("ICD9CM_1")) |>
    #NOTE: need to cope with ccs NA cases
    mutate(ccs = ifelse(is.na(ccs), "-1", ccs)) |> # CCS category was coded as positive INT, use -1 to denote other/missing cases
    # appending patient info
    mutate(birth_year = substr(as.character(ID_BIRTHYM), 1, 4) |> as.integer()) |>
    mutate(age = year - birth_year) |>
    mutate(pat_is_not_male = ifelse(ID_S == 1, 0, 1)) |>
    filter(!is.na(pat_is_not_male), !is.na(age)) |>
    collect() |>
    setDT()
  # e <- Sys.time()
  log_info("...done")
  
  return(merged_df)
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
    log(T_DOT + 1) ~ age + age**2 + pat_is_not_male + pat_monthly_record_counts + severity_index | ccs,
    data = merged_df
  )
  func_fe_model <- feols(
    log(T_DOT + 1) ~ age + age**2 + pat_is_not_male + pat_monthly_record_counts + severity_index | ccs + FUNC_TYPE,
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
  ][
    , `:=`(
      visit_quality = total_predicted_dots / n_cases,
      visit_performance = total_dots / total_predicted_dots,
      visit_func_quality = total_func_predicted_dots / n_cases,
      visit_func_performance = total_dots / total_func_predicted_dots
    )
  ]
  log_info("...done")
  return(group_df)
}


# Main --------------------------------------------------------------------


# run the pipeline

OVERRIDE <- FALSE # whether to override existing results


start_year <- 2018
end_year <- 2000


log_info("Program starts!")
for (year in start_year:end_year) {
  
  
  for (month in 1:12) {
    
    
    # log_info(sprintf("...processing for month=%02d", month))
    
    # output destination for raw visit level
    output_dir_raw <- fs::path(sprintf("data/processed/raw-visit-level/year=%d", year))
    if (!fs::dir_exists(output_dir_raw)) {fs::dir_create(output_dir_raw)}
    output_file_raw <- file.path(output_dir_raw, sprintf("data-%02d.parquet", month))
    
    # output destination for agg results
    # output_dir <- fs::path(sprintf("data/processed/new-decomp/year=%d", year))
    # if (!fs::dir_exists(output_dir)) {fs::dir_create(output_dir)}
    # output_file <- file.path(output_dir, sprintf("data-%02d.parquet", month))
    # 
    
    # early skipping logic
    # e.g.
    if (!OVERRIDE) {
      if (fs::file_exists(output_file_raw)) {
        log_info("Year {year} data already exists, skip to next year")
        next
      }
    }
    
    
    # Main pipeline w/ error handling
    tryCatch(
      {
        # main process logic
        
        # 1. get raw visit level merged data
        merged_df <- get_merged_data(year, month)
        # add_residualized_metrics(merged_df)
        
        log_info("...saving raw data to {output_file_raw}")
        arrow::write_parquet(merged_df, output_file_raw)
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
          rm(result_data); gc()
        }
        
      } # end of finally
    ) # end of try-catch
    
    
  } # end of month for loop
} # end of year for loop



















