#' @README
#' ======
#' - Author: Liang-Cheng Chen
#' - created_at: 2025-05-14
#' - modified_at:
#'    - 
#'   
#' 
#' What does this file do?
#' =======================
#' - Calculate firm (hospital) characteristics including:
#' 
#'   1. num of years (in our sample)
#'   2. num of specialties
#'   3. private / public
#'   4. medical levels (e.g. 教學醫院)
#'   
#' 
#' 
#' What does this file take?
#' =========================
#' - Raw Data: 
#'  - OPDTE[89-109]
#'  - ENROL[89-109]
#'  - Health-13: OST_RESMF[89-109] 
#' 
#' 
#' 
#' What does this file output?
#' ===========================
#' - 


# Packages ----------------------------------------------------------------

library(data.table)
library(arrow)
library(dplyr)



# Setups ------------------------------------------------------------------

PIPELINE_NAME <- "hospital-info-patch"

# logger
source("R/logger.R")

log_info <- get_logger(name = PIPELINE_NAME, level = "INFO")
log_error <- get_logger(name = PIPELINE_NAME, level = "ERROR")




# Functions ---------------------------------------------------------------

#' Main worker function
process_single_year <- function(year) {
  
  target_file <- find_nhi_hosp_file(year)
  
  target_df <- arrow::open_dataset(target_file) |>
    # head() |>
    collect() |>
    as.data.table()
  
  target_df[, n_funcs := rowSums(.SD), .SDcols = grep('^FUNC_', names(target_df), value = T)]
  
  result_df <- target_df[
    , .(n_funcs = mean(n_funcs))
    , by = .(HOSP_ID)
  ]
  
  result_df[, year := year]
  
  return(result_df)
}



find_nhi_hosp_file <- function(year) {
  
  roc_year <- fifelse(year > 1911, year - 1911, year)
  
  DATA_FOLDER <- "E:/H111235/data/PARQUET"
  
  target_files <- list.files(
    DATA_FOLDER,
    # keep only western doctor data
    pattern = sprintf("OST_RESMF%d", roc_year),
    full.names = T
  )
  
  return(target_files)
}





# Main --------------------------------------------------------------------

start_year <- 2000
end_year <- 2020


# N funcs
data_list <- vector('list', length = length(start_year:end_year))
for (target_year in start_year:end_year) {
  
  idx <- target_year - 1999
  data_list[[idx]] <- process_single_year(target_year)
  
}






df <- rbindlist(data_list)

output_dir <- sprintf("data/processed/%s", PIPELINE_NAME)
if (!fs::dir_exists(output_dir)) {
  fs::dir_create(output_dir)
}

write_parquet(df, sprintf("%s/hospital-n-funcs.parquet", output_dir))



# average age of docs
full_df <- arrow::read_parquet("data/processed/full-regression-data.parquet")

age_per_hosp <- full_df[
  , .(
    n_doctors = uniqueN(PRSN_ID),
    avg_age = mean(age, na.rm = T)
  )
  , by = .(HOSP_ID)
]


# merged data

df[, HOSP_ID := as.character(HOSP_ID)]
hosp_df <- df[, .(n_funcs = mean(n_funcs)), by = c("HOSP_ID")]

age_per_hosp[, HOSP_ID := as.character(HOSP_ID)]

merged_df <- merge.data.table(hosp_df, age_per_hosp, by = c("HOSP_ID"), all.x = T, all.y = T)


mean(is.na(merged_df$n_funcs) | is.na(merged_df$avg_age))

write_parquet(merged_df, sprintf("%s/hospital-avg-info.parquet", output_dir))


# Test --------------------------------------------------------------------





tmp <- process_single_year(2020)










