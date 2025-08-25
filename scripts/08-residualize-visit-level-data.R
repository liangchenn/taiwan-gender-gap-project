#' @README
#' ======
#' - Author: Liang-Cheng Chen
#' - created_at: 2024-11-15
#' - modified_at:
#'    - 2024-11-18: add post-processing code to combine all monthly data into one file
#'    - 2024-11-20: add ICD code to severity index data
#'    - 2024-12-04: add ICD CCS category
#'    - 2024-12-11: fix pipeline (CCS NA leads to inconsistent size between residuals and the original data)
#' 
#' What does this file do?
#' =======================
#' - Want to build residualized
#' 
#' 
#' What does this file take?
#' =========================
#' - Raw Data: OPDTE[89-109], ENROL[89-109]
#' 
#' 
#' What does this file output?
#' ===========================
#' - OPDTE intermediate data in data/raw/year={yyyy}/part-0.parquet
#' 
#' 



# Setups ------------------------------------------------------------------

PIPELINE_NAME <- "new-visit-level-data"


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


process_single_year_month <- function(target_year, target_month) {
  
  log_info(sprintf("Start to process %d-%02d data", target_year, target_month))
  
  
  # 1. DATA
  # data files
  log_info("...fetching OPDTE and ENROL files")
  opdte_file <- find_opdte_file_by_year(target_year)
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
  
  
  # 2. residualize total_dots ~ pat gender + pat age + unique ICDs
  # # append some patient information
  # log_info("...appending pat info to merged data")
  # merged_df[, birth_year := substr(as.character(ID_BIRTHYM), 1, 4) |> as.integer()]
  # merged_df[, age := year - birth_year]
  # merged_df[, pat_is_not_male := fifelse(ID_S == 1, 0, 1)]
  # append patients' current month ICD info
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
  model <- feols(
    T_DOT ~ pat_is_not_male + pat_monthly_record_counts + severity_index | age + ccs,
    data = merged_df
  )
  model2 <- feols(
    T_DOT ~ pat_is_not_male + pat_monthly_record_counts + severity_index | age + ccs + FUNC_TYPE,
    data = merged_df
  )
  log_info("......done")
  
  log_info("...aggregating residualized dots")
  merged_df[, residual_dots := model$residuals]
  merged_df[, func_residual_dots := model2$residuals]
  # create doctor group data
  group_df <- merged_df[
    , .(
      avg_pat_age = mean(age, na.rm=T),
      avg_pat_female_ratio = mean(pat_is_not_male, na.rm = T),
      # avg_pat_ICDs = mean(pat_monthly_unique_ICDs, na.rm = T),
      avg_pat_record_counts = mean(pat_monthly_record_counts, na.rm = T),
      avg_pat_severity_index = mean(severity_index, na.rm = T),
      total_dots = sum(T_DOT, na.rm = T),
      total_dots_residuals = sum(residual_dots, na.rm = T),
      total_func_dots_residuals = sum(func_residual_dots, na.rm = T),
      n_patients = n_distinct(ID),
      n_visits = .N
    )
    , by = .(year, month, FUNC_TYPE, PRSN_ID)
  ]
  log_info("......done")
  
  return(group_df) 
}





# Main --------------------------------------------------------------------


# s <- Sys.time()
# tmp <- process_single_year_month(2008, 12)
# e <- Sys.time()
# print(e - s)


# run the pipeline

OVERRIDE <- FALSE # whether to override existing results


start_year <- 2020
end_year <- 2000


log_info("Program starts!")
for (year in start_year:end_year) {
  
  
  for (month in 1:12) {
    
    
    # log_info(sprintf("...processing for month=%02d", month))
    
    # output destination
    output_dir <- fs::path(sprintf("data/processed/new-visit-level/year=%d", year))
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




# Post-processing ---------------------------------------------------------

visit_level_data_files <- c()
for (subdir in fs::dir_ls("data/processed/new-visit-level/")) {

  tmpfiles <- list.files(subdir, pattern = "*.parquet", full.names = T)
  visit_level_data_files <- c(visit_level_data_files, tmpfiles)

}
all_df <- open_dataset(visit_level_data_files) |>
  select(
    year, month, PRSN_ID, FUNC_TYPE,
    total_dots_residuals, total_func_dots_residuals, avg_pat_age, avg_pat_female_ratio, avg_pat_record_counts
  ) |>
  collect() |>
  setDT()
write_parquet(all_df, "data/processed/new-visit-level/patient-visit-level-data.parquet")




# Testing -----------------------------------------------------------------
# 
# test_df <- process_single_year_month(2019, 5)
# 
# fwrite(test_df, "test-data.csv")
# 


