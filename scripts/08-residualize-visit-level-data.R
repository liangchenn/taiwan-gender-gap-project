#' README
#' ======
#' 
#' What does this file do?
#' =======================
#' - Want to build residualized total dots for each patient on each records
#' - Residualize total dots by pat gender + pat age + unique ICDs + pat record counts
#' 
#' 
#' What does this file take?
#' =========================
#' - Raw Data: OPDTE[89-109], ENROL[89-109]
#' - Processed Data:
#'   - main func type: monthly doctors' main func type data `data/processed/main-func-type/data-%d.parquet`
#' 
#' 
#' What does this file output?
#' ===========================
#' - OPDTE intermediate data in data/raw/year={yyyy}/part-0.parquet
#' 
#' 



# Setups ------------------------------------------------------------------

PIPELINE_NAME <- "visit-level-data"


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
  opdte_file <- find_opdte_file_by_year(target_year)[target_month]
  enrol_file <- find_enrol_file_by_year(target_year)[target_month]
  
  # load datasets
  log_info(sprintf("......openning doctors' monthly main-func-type data for target_year=%d", target_year))
  MAIN_FUNC_TYPE_DATA_FILE <- sprintf("data/processed/main-func-type/data-%d.parquet", target_year)
  main_type_dataset <- open_dataset(MAIN_FUNC_TYPE_DATA_FILE) |>
    select(year, month, PRSN_ID, FUNC_TYPE) |>
    distinct()
  
  log_info("......openning main OPDTE data")
  opdte_dataset <- open_dataset_fix_sch(opdte_file) |>
    rename_with(toupper) |>
    select(FEE_YM, HOSP_ID, FUNC_TYPE, ID, PRSN_ID, ICD9CM_1, T_DOT) |>
    mutate(
      year=substr(as.character(FEE_YM), 1, 4) |> as.integer(), 
      month=substr(as.character(FEE_YM), 5, 6) |> as.integer()
    ) |>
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
    inner_join(main_type_dataset, by = c("year", "month", "PRSN_ID", "FUNC_TYPE")) |>
    # merge patients info
    left_join(enrol_dataset, by = c("ID")) |>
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
  merged_df[, pat_monthly_unique_ICDs := uniqueN(ICD9CM_1), by = .(ID)] # b/c this is already a monthly data
  merged_df[, pat_monthly_record_counts := .N, by = .(ID)]
  log_info("......done")
  #TODO: maybe we could add ICD severity level from R's package
  # drop NA
  # merged_df <- merged_df[!is.na(pat_is_not_male)]
  # regression FE model
  log_info("...residualizaing total dots variable")
  # regression model for residualize total dots
  model <- feols(
    T_DOT ~ pat_is_not_male + pat_monthly_unique_ICDs + pat_monthly_record_counts | age,
    data = merged_df
  )
  log_info("......done")
  
  log_info("...aggregating residualized dots")
  merged_df[, residual_dots := model$residuals]
  # create doctor group data
  group_df <- merged_df[
    , .(
      avg_pat_age = mean(age, na.rm=T),
      avg_pat_female_ratio = mean(pat_is_not_male, na.rm = T),
      avg_pat_ICDs = mean(pat_monthly_unique_ICDs, na.rm = T),
      avg_pat_record_counts = mean(pat_monthly_record_counts, na.rm = T),
      total_dots = sum(T_DOT, na.rm = T),
      total_dots_residuals = sum(residual_dots, na.rm = T),
      n_patients = n_distinct(ID),
      n_visits = .N
    )
    , by = .(year, month, FUNC_TYPE, PRSN_ID)
  ]
  log_info("......done")
  
  return(group_df) 
}





# Main --------------------------------------------------------------------

# run the pipeline

OVERRIDE <- FALSE # whether to override existing results


start_year <- 2020
end_year <- 2000


log_info("Program starts!")
for (year in start_year:end_year) {
  
  
  for (month in 1:12) {
    
    
    # log_info(sprintf("...processing for month=%02d", month))
    
    # output destination
    output_dir <- fs::path(sprintf("data/processed/visit-level/year=%d", year))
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

visit_level_data_files <- c()
for (subdir in fs::dir_ls("data/processed/visit-level")) {
  visit_level_data_files <- c(visit_level_data_files, fs::dir_ls(subdir))
}
all_data <- arrow::open_dataset(visit_level_data_files) |>
    select(year, month, PRSN_ID, FUNC_TYPE, avg_pat_age, avg_pat_female_ratio, avg_pat_ICDs, avg_pat_record_counts, total_dots_residuals) |>
    collect() |>
    setDT()
write_parquet(all_data, "data/processed/visit-level-data.parquet")


# Testing -----------------------------------------------------------------

# opdte_files <- find_opdte_file_by_year(2020)
# enrol_files <- find_enrol_file_by_year(2020)
# 
# midx <- 10
# 
# 
# 
# 
# 
# main_type_dataset <- open_dataset("data/processed/main-func-type/data-2020.parquet") |>
#   select(year, month, PRSN_ID, FUNC_TYPE) |>
#   distinct()
# 
# opdte_dataset <- open_dataset_fix_sch(opdte_files[midx]) |>
#   rename_with(toupper) |>
#   select(FEE_YM, HOSP_ID, FUNC_TYPE, ID, PRSN_ID, ICD9CM_1, T_DOT) |>
#   mutate(
#     year=substr(as.character(FEE_YM), 1, 4) |> as.integer(), 
#     month=substr(as.character(FEE_YM), 5, 6) |> as.integer()
#   ) |>
#   distinct()
# 
# enrol_dataset <- open_dataset(enrol_files[midx]) |>
#   rename_with(toupper) |>
#   filter(ID_STATUS == 1) |>
#   select(ID, ID_S, ID_BIRTHYM) |>
#   distinct()
# 
# 
# 
# s <- Sys.time()
# merged_df <- opdte_dataset |>
#   # keep only main func type records for doctors' patients
#   inner_join(main_type_dataset, by = c("year", "month", "PRSN_ID", "FUNC_TYPE")) |>
#   # merge patients info
#   left_join(enrol_dataset, by = c("ID")) |>
#   collect()
# e <- Sys.time()
# print(e - s)
# 
# 
# 
# 
# 
# library(fixest)
# 
# 
# 
# setDT(merged_df)
# tmp <- head(merged_df)
# 
# 
# 
# # append some patient information
# merged_df[, birth_year := substr(as.character(ID_BIRTHYM), 1, 4) |> as.integer()]
# merged_df[, age := year - birth_year]
# merged_df[, pat_is_not_male := fifelse(ID_S == 1, 0, 1)]
# 
# # append patients' current month ICD info
# merged_df[, pat_monthly_unique_ICDs := uniqueN(ICD9CM_1), by = .(year, month, ID)]
# #TODO: maybe we could add ICD severity level from R's package
# 
# # drop NA
# merged_df <- merged_df[!is.na(pat_is_not_male)]
# 
# # regression model for residualize total dots
# model <- feols(
#   T_DOT ~ pat_is_not_male + pat_monthly_unique_ICDs | age + FUNC_TYPE,
#   data = merged_df
# )
# 
# 
# merged_df[, residual_dots := model$residuals]
# 
# 
# group_df <- merged_df[
#   , .(
#     avg_pat_age = mean(age, na.rm=T),
#     avg_pat_female_ratio = mean(pat_is_not_male, na.rm = T),
#     avg_pat_ICDs = mean(pat_monthly_unique_ICDs, na.rm = T),
#     total_dots_residuals = sum(residual_dots),
#     n_patients = n_distinct(ID),
#     n_visits = .N
#   )
#   , by = .(year, month, FUNC_TYPE, PRSN_ID)
# ]
# 
# arrow::write_parquet(merged_df, "data/processed/test-merged-pat-visit-data.parquet")
# arrow::write_parquet(group_df, "data/processed/test-group-pat-visit-data.parquet")
# 
# 
# 
# 
# 
# mutate(ifelse(x %in% icd_list_1, "cate1", ifelse(x %in% )))
# 
# 
# 
